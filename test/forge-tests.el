;;; forge-tests.el --- Tests for Forge  -*- lexical-binding: t -*-

(require 'ert)
(require 'forge-github)

(ert-deftest forge-merge-pullreq-passes-repo-to-pull-callback ()
  "The callback passed to `forge--pull' accepts its repository argument."
  (let* ((repo (make-instance 'forge-github-repository
                              :id "forge-test-repo"
                              :owner "owner"
                              :name "name"
                              :remote "origin"))
         (topic (make-instance 'forge-pullreq
                               :id "forge-test-pullreq"
                               :repository "forge-test-repo"
                               :number 1
                               :their-id "github-pullreq-id"))
         mutation-callback
         refreshed)
    (cl-letf (((symbol-function 'forge--query)
               (lambda (_object _query _variables &rest args)
                 (setq mutation-callback (plist-get args :callback))))
              ((symbol-function 'forge--pull)
               (lambda (_repo callback &rest _)
                 (funcall callback repo)))
              ((symbol-function 'forge--pullreq-branch-active)
               (lambda (_topic) "topic"))
              ((symbol-function 'forge--branch-pullreq)
               (lambda (_topic) nil))
              ((symbol-function 'magit-get-local-upstream-branch)
               (lambda (_branch) "main"))
              ((symbol-function 'magit-call-git)
               (lambda (&rest _) nil))
              ((symbol-function 'magit-pull-arguments)
               (lambda () nil))
              ((symbol-function 'forge-refresh-buffer)
               (lambda () (setq refreshed t))))
      (forge--merge-pullreq repo topic nil 'merge)
      (should (functionp mutation-callback))
      (funcall mutation-callback nil)
      (should refreshed))))

(cl-defun forge-test--run-github-merge
    (method delete-branch &key delete-status expected-head (merged-head "pr-head")
            (local-tip "pr-head") (confirmed-tip local-tip))
  (let* ((repo (make-instance 'forge-github-repository
                              :id "forge-test-repo"
                              :owner "owner"
                              :name "name"
                              :remote "origin"))
         (topic (make-instance 'forge-pullreq
                               :id "forge-test-pullreq"
                               :repository "forge-test-repo"
                               :number 1
                               :their-id "github-pullreq-id"))
         mutation-callback
         git-calls
         messages
         prompt
         refreshed)
    (cl-letf (((symbol-function 'forge--query)
               (lambda (_object _query _variables &rest args)
                 (setq mutation-callback (plist-get args :callback))))
              ((symbol-function 'forge--pull)
               (lambda (_repo callback &rest _)
                 (funcall callback repo)))
              ((symbol-function 'forge--pullreq-branch-active)
               (lambda (_topic) "topic"))
              ((symbol-function 'forge--branch-pullreq)
               (lambda (_topic) nil))
              ((symbol-function 'magit-get-local-upstream-branch)
               (lambda (_branch) "main"))
              ((symbol-function 'magit-rev-verify)
               (lambda (ref)
                 (should (equal ref "refs/heads/topic"))
                 (if prompt confirmed-tip local-tip)))
              ((symbol-function 'magit-call-git)
               (lambda (&rest args)
                 (push args git-calls)
                 (if (equal args '("branch" "-D" "topic"))
                     (or delete-status 0)
                   0)))
              ((symbol-function 'magit-pull-arguments)
               (lambda () nil))
              ((symbol-function 'y-or-n-p)
               (lambda (question)
                 (setq prompt question)
                 delete-branch))
              ((symbol-function 'message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages)))
              ((symbol-function 'forge-refresh-buffer)
               (lambda () (setq refreshed t))))
      (forge--merge-pullreq repo topic expected-head method)
      (funcall mutation-callback
               `((mergePullRequest (pullRequest (headRefOid . ,merged-head)))))
      (list :git-calls (nreverse git-calls)
            :messages (nreverse messages)
            :prompt prompt
            :refreshed refreshed))))

(ert-deftest forge-merge-pullreq-rewritten-methods-prompt-before-deleting ()
  "Squash and rebase merges prompt before force-deleting the local branch."
  (dolist (method '(squash rebase))
    (let ((result (forge-test--run-github-merge method t)))
      (should (string-match-p
               (format "merged with %s" method)
               (plist-get result :prompt)))
      (should (member '("branch" "-D" "topic")
                      (plist-get result :git-calls)))
      (should (member "Deleted local branch topic"
                      (plist-get result :messages)))
      (should (plist-get result :refreshed)))))

(ert-deftest forge-merge-pullreq-reports-failed-force-delete ()
  "A failed force-delete is reported and the buffer still refreshes."
  (let ((result (forge-test--run-github-merge 'squash t :delete-status 1)))
    (should (member '("branch" "-D" "topic")
                    (plist-get result :git-calls)))
    (should (member "Could not delete local branch topic (see Magit process buffer)"
                    (plist-get result :messages)))
    (should-not (member "Deleted local branch topic"
                        (plist-get result :messages)))
    (should (plist-get result :refreshed))))

(ert-deftest forge-merge-pullreq-keeps-branch-if-merged-head-does-not-match ()
  "Force-deletion requires a known PR head matching the local branch tip."
  (dolist (options '((:local-tip "local-only")
                     (:merged-head nil)
                     (:expected-head "expected-head" :merged-head "pr-head")))
    (let ((result (apply #'forge-test--run-github-merge 'squash t options)))
      (should-not (plist-get result :prompt))
      (should-not (member '("branch" "-D" "topic")
                          (plist-get result :git-calls)))
      (should (string-prefix-p "Kept local branch topic"
                               (car (plist-get result :messages))))
      (should (plist-get result :refreshed)))))

(ert-deftest forge-merge-pullreq-keeps-branch-if-tip-changes-during-confirmation ()
  "A branch that moves while the deletion prompt is open is kept."
  (let ((result (forge-test--run-github-merge
                 'rebase t :confirmed-tip "local-only")))
    (should (plist-get result :prompt))
    (should-not (member '("branch" "-D" "topic")
                        (plist-get result :git-calls)))
    (should (member "Kept local branch topic because its tip changed during confirmation"
                    (plist-get result :messages)))
    (should (plist-get result :refreshed))))

(ert-deftest forge-merge-pullreq-rewritten-method-can-keep-local-branch ()
  "Declining a squash merge cleanup keeps the local branch and refreshes."
  (let ((result (forge-test--run-github-merge 'squash nil)))
    (should (string-match-p "unmerged" (plist-get result :prompt)))
    (should-not (member '("branch" "-D" "topic")
                        (plist-get result :git-calls)))
    (should-not (member '("branch" "-d" "topic")
                        (plist-get result :git-calls)))
    (should (member "Kept local branch topic" (plist-get result :messages)))
    (should (plist-get result :refreshed))))

(ert-deftest forge-merge-pullreq-merge-uses-safe-branch-delete ()
  "A merge commit keeps the branch ancestry, so cleanup needs no prompt."
  (let ((result (forge-test--run-github-merge 'merge t)))
    (should-not (plist-get result :prompt))
    (should (member '("branch" "-d" "topic")
                    (plist-get result :git-calls)))
    (should (plist-get result :refreshed))))
