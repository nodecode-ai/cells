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
as (ID REASON), or NIL. SEARCH reads it as `find' does, where a filter follows."
  (destructuring-bind (text . opens) operand
    (let ((path (absolute-path (without-glob text) directory home)))
      (cond ((and opens (uiop:string-prefix-p "/" text))
             '("rm-empty-variable"
               "a path that begins with a variable: empty, it deletes from the root; write ${NAME:?}"))
            ((null path) nil)
            ((if search (or (within-p (home-directory) path) (string= path "/") (string= path home))
                 (critical-path-p path))
             '("rm-critical"
               "deletion of a critical path (the root, a top-level folder, home, or a parent directory)"))
            ((or (protected-path-p path) (cell-folder-p path))
             '("rm-protected"
               "deletion in a protected folder (settings, keys, another program's own data)"))))))

(defun deletion-refusal (text &optional directory)
  "What in the shell command TEXT, run in DIRECTORY, deletes what it must not,
as a refusal's words, or NIL."
  (walk-commands
   text
   (lambda (name operands directory remote)
     (flet ((judge (operands &rest keys)
              (dolist (operand operands)
                (let ((rule (apply #'deletion-rule operand directory (if remote "/home/~" (home-directory)) keys)))
                  (when rule
                    (return-from deletion-refusal
                      (format nil "rule ~a (~a) matched ~s" (first rule) (second rule)
                              (format nil "~a ~a" name (car operand)))))))))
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
  nil)
