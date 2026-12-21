;; forge-fixes.el — workarounds for forge API-merge bugs  -*- lexical-binding: t; -*-
;; Checked against forge-20261203.2123.  Drop once fixed upstream.
;; Unreported yet: magit/forge interactions are limited to collaborators
;; until 2027; draft issue + patch are in ../notes/forge-merge-issue/.

;; %% version guard
;; These override upstream code wholesale, so re-check them when forge updates.
(with-eval-after-load 'forge
  (let ((desc (cadr (assq 'forge package-alist))))
    (when (and desc (not (equal (package-desc-version desc) '(20261203 2123))))
      (display-warning
       'forge-fixes
       (format "forge is now %s; re-check config/forge-fixes.el (written for 20261203.2123)"
               (package-version-join (package-desc-version desc)))))))

;; %% forge-merge: head hash from refs/pullreqs/N
;; Upstream derefs the PR's head branch by bare name, which errors
;; ("<branch> cannot be dereferenced as a commit") unless a local branch of
;; that name exists.  Use the fetched refs/pullreqs/N head instead, falling
;; back to a local branch, else no expectedHeadOid.  Keeps the original
;; interactive spec (pick PR, then merge/squash/rebase).
(with-eval-after-load 'forge-commands
  (defun my/forge-merge (pullreq method)
    (let* ((pullreq (forge-get-pullreq pullreq))
           (ref (or (forge--pullreq-ref pullreq)
                    (forge--pullreq-branch-internal pullreq))))
      (forge--merge-pullreq (forge-get-repository pullreq) pullreq
                            (and ref (magit-commit-oid ref t))
                            method)))
  (advice-add 'forge-merge :override #'my/forge-merge))

;; %% forge--merge-pullreq: post-merge callback arity
;; Upstream's callback takes no args, but `forge--pull' calls it with REPO
;; ("Wrong number of arguments: (0 . 0), 1"), so the cleanup (checkout
;; base, pull, delete PR branch, refresh) never ran.
(with-eval-after-load 'forge-github
  (cl-defmethod forge--merge-pullreq
    ((repo forge-github-repository) (topic forge-pullreq) hash method)
    (forge-mutate topic mergePullRequest
      ((pullRequestId (oref topic their-id))
       (mergeMethod (upcase (symbol-name method)))
       (and hash (expectedHeadOid hash)))
      :callback
      (lambda (&rest _)
        (forge--pull
         repo
         (lambda (&rest _)
           (when-let* ((branch (or (forge--pullreq-branch-active topic)
                                   (forge--branch-pullreq topic)))
                       (upstream (magit-get-local-upstream-branch branch))
                       (remote (oref repo remote)))
             (magit-call-git "checkout" upstream)
             (magit-call-git "pull" "--ff-only" remote (magit-pull-arguments))
             (magit-call-git "branch" "-d" branch))
           (forge-refresh-buffer)))))))
