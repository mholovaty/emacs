Disclosure: I used an LLM (Claude) to help track these down. I checked the findings myself, and they may still be wrong.

Magit 20261208.925, Transient 20261113.1458, Forge 20261203.2123, Git 2.53.0, Emacs 30.2, gnu/linux. The same code appears to be on main.

I was merging a GitHub PR from its topic buffer (`M`, then `a` for API, then `r` for rebase). The PR's head branch existed only as `origin/<branch>` and `refs/pullreqs/42`, not as a local branch.

1. The merge failed before any request was sent:

       magit-commit-oid: data/mod-command-keys-plain cannot be dereferenced as a commit

   `forge-merge` seems to resolve `(forge--pullreq-branch-internal pullreq)`, the bare head-ref name. Maybe `forge--pullreq-ref` (`refs/pullreqs/N`) should be tried first.

2. After working around that, the merge succeeded, but then:

       error in process filter: Wrong number of arguments: (0 . 0), 1

   It looks like the callback in the GitHub `forge--merge-pullreq` is `(lambda () ...)`, while `forge--pull` calls it with `repo`. If so, the post-merge cleanup never runs.

3. With that fixed too, a squash merge of a PR whose branch I had checked out went through, but the cleanup then failed:

       Git error: the branch 'feat/game-vocabulary' is not fully merged

   The cleanup uses `git branch -d`, which I think will always refuse after a squash or rebase merge. One option would be `-D` only when the local branch is exactly the head that was merged.

A possible patch against main (d4b3d19) is below. It byte-compiles cleanly. I've been running the equivalent as local overrides. The first two hunks worked in real merges. I've only checked the third against the leftover branch, not in a fresh merge:

<details><summary>patch</summary>

```diff
diff --git a/lisp/forge-commands.el b/lisp/forge-commands.el
index c8e24a5..424f1aa 100644
--- a/lisp/forge-commands.el
+++ b/lisp/forge-commands.el
@@ -1155,8 +1155,10 @@ as merged."
   (let ((pullreq (forge-get-pullreq pullreq)))
     (forge--merge-pullreq (forge-get-repository pullreq)
                           pullreq
-                          (magit-commit-oid
-                           (forge--pullreq-branch-internal pullreq))
+                          (and-let ((ref (or (forge--pullreq-ref pullreq)
+                                             (forge--pullreq-branch-internal
+                                              pullreq))))
+                            (magit-commit-oid ref t))
                           method)))
 
 (defun forge-select-merge-method ()
diff --git a/lisp/forge-github.el b/lisp/forge-github.el
index 7d9b1fc..74e33ad 100644
--- a/lisp/forge-github.el
+++ b/lisp/forge-github.el
@@ -1417,14 +1417,17 @@
     (lambda (_)
       (forge--pull
        repo
-       (lambda ()
+       (lambda (_)
          (when-let* ((branch (or (forge--pullreq-branch-active topic)
                                  (forge--branch-pullreq topic)))
                      (upstream (magit-get-local-upstream-branch branch))
                      (remote (oref repo remote)))
            (magit-call-git "checkout" upstream)
            (magit-call-git "pull" "--ff-only" remote (magit-pull-arguments))
-           (magit-call-git "branch" "-d" branch)
+           (magit-call-git "branch"
+                           (if (and hash (equal (magit-rev-parse branch) hash))
+                               "-D" "-d")
+                           branch)
            (forge-refresh-buffer)))))))
 
 ;;; _
```
</details>

I haven't reproduced this in a clean Emacs yet. I can add a backtrace if that helps.
