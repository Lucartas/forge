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
