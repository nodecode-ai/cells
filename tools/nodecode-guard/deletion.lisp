;;;; deletion.lisp --- the rules a command's deletions are held to.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Loaded after shell.lisp, which reads the command, and sandbox.lisp, which
;;;; knows the protected folders: a running image takes an edit in file order.

(in-package #:nodecode-guard)

(defun without-glob (path)
  "PATH, or the folder a trailing /* empties."
  (if (uiop:string-suffix-p path "/*") (concatenate 'string (subseq path 0 (- (length path) 2)) "/") path))

(defun deletion-rule (operand directory home &key search)
  "The rule deleting OPERAND, a (TEXT . OPENS-MAYBE-P) run in DIRECTORY, breaks,
as (ID REASON PATH), or NIL. SEARCH reads it as `find' does, where a filter follows."
  (destructuring-bind (text . opens) operand
    (let ((path (absolute-path (without-glob text) directory home)))
      (cond ((and opens (uiop:string-prefix-p "/" text))
             (list "rm-empty-variable"
                   "a path that begins with a variable: empty, it deletes from the root; write ${NAME:?}" path))
            ((null path) nil)
            ((if search (or (within-p (home-directory) path) (string= path "/") (string= path home))
                 (critical-path-p path))
             (list "rm-critical"
                   "deletion of a critical path (the root, a top-level folder, home, or a parent directory)" path))
            ((or (protected-path-p path) (cell-folder-p path))
             (list "rm-protected"
                   "deletion in a protected folder (settings, keys, another program's own data)" path))))))

(defun deletion-findings (text &optional directory)
  "What in the shell command TEXT, run in DIRECTORY, deletes what it must not:
((RULE REASON PATH SHOWN) ...), in order."
  (let ((findings '()))
    (walk-commands
     text
     (lambda (name operands directory remote)
       (flet ((judge (operands &rest keys)
                (dolist (operand operands)
                  (let ((rule (apply #'deletion-rule operand directory (if remote "/home/~" (home-directory)) keys)))
                    (when rule (push (append rule (list (format nil "~a ~a" name (car operand)))) findings))))))
         (cond ((member name '("rm" "rmdir" "unlink" "shred") :test #'string=)
                (judge (remove-if (lambda (operand) (uiop:string-prefix-p "-" (car operand))) operands)))
               ((and (string= name "find")
                     (loop for (word next) on (mapcar #'car operands)
                           thereis (or (string= word "-delete")
                                       (and (member word '("-exec" "-execdir") :test #'string=)
                                            (member next '("rm" "/bin/rm" "/usr/bin/rm") :test #'equal)))))
                (judge (loop for operand in operands
                             until (and (plusp (length (car operand))) (find (char (car operand) 0) "-!"))
                             collect operand)
                       :search t)))))
     :directory directory)
    (nreverse findings)))

(defun deletion-refusal (text &optional directory)
  "The worst of TEXT's DELETION-FINDINGS as a refusal's words, or NIL."
  (let* ((findings (deletion-findings text directory))
         (worst (or (find "rm-protected" findings :key #'first :test-not #'string=) (first findings))))
    (when worst
      (destructuring-bind (rule reason path shown) worst
        (declare (ignore path))
        (format nil "rule ~a (~a) matched ~s" rule reason shown)))))
