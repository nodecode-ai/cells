;;;; settings.lisp --- a program's settings open to the command that names them, a copy kept first.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Writing a program's settings is ordinary work, and a question on each would
;;;; teach the person to press Allow. So a command that names a settings folder,
;;;; by writing in it, entering it or WRITING, may write that one folder,
;;;; unasked. What it does not name stays read-only: the script whose variable
;;;; came out empty names nothing.
;;;;
;;;; The box cannot tell a write from a deletion, so what a named folder held is
;;;; copied first, at most once an hour, under guard-copies/ in Nodecode's home,
;;;; where no command writes. A folder of more than +COPY-FILES+ files is some
;;;; program's data rather than its settings, and is opened without one.
;;;;
;;;; Keys, wallets, browser profiles and the config's `protected' folders are the
;;;; exception: a write there asks, as a deletion anywhere closed does.

(in-package #:nodecode-guard)

(defparameter +secret-folders+
  '("~/.ssh" "~/.gnupg" "~/.password-store" "~/.local/share/keyrings" "~/.local/share/kwalletd"
    "~/.aws" "~/.azure" "~/.kube" "~/.docker" "~/.netrc" "~/.git-credentials" "~/.config/gcloud" "~/.config/gh"
    "~/.mozilla" "~/.thunderbird" "~/.zen" "~/.librewolf" "~/.floorp" "~/.chrome-cdp-profile"
    "~/.config/google-chrome" "~/.config/chromium"
    "~/.config/BraveSoftware" "~/.config/microsoft-edge" "~/.config/vivaldi"
    "~/.electrum" "~/.bitcoin" "~/.bitmonero" "~/.ethereum" "~/.foundry" "~/.config/solana" "~/.local/share/solana"
    "~/.config/Ledger Live" "~/.config/Exodus")
  "Where keys, wallets and signed-in browsers are kept.")

(defun secret-path-p (path)
  "Whether a write to PATH, one of the closed ones, is asked about."
  (some (lambda (folder) (within-p path (expand-folder folder)))
        (append +secret-folders+ (setting :protected))))

;;; --- the copy ---------------------------------------------------------------

(defparameter +copy-files+ 5000 "The most files a folder has for a copy to be kept.")
(defparameter +copies-kept+ 5 "How many copies of one folder are kept.")

(defvar *copied* '() "((PATH . TIME) ...): when each folder was last copied, or found too large.")
(defvar *copied-lock* (sb-thread:make-mutex :name "nodecode-guard copies"))

(defun copies-folder () (format nil "~a/guard-copies" (nodecode-directory)))

(defun own-run (&rest argv)
  "Run ARGV, the guard's own and outside any box => its output, or NIL when it failed."
  (let ((*own-run* t))
    (multiple-value-bind (output error status)
        (ignore-errors (uiop:run-program argv :output :string :ignore-error-status t))
      (declare (ignore error))
      (and (eql status 0) output))))

(defun few-files-p (path)
  "Whether PATH holds at most +COPY-FILES+ files, found within two seconds."
  (let ((count (own-run "timeout" "2" "bash" "-c" "set -o pipefail; find \"$1\" -printf . | head -c \"$2\" | wc -c" "_"
                        path (princ-to-string (1+ +copy-files+)))))
    (and count (<= (or (parse-integer count :junk-allowed t) (1+ +copy-files+)) +copy-files+))))

(defun copy-stamp ()
  (multiple-value-bind (s m h day month year) (get-decoded-time)
    (format nil "~4,'0d-~2,'0d-~2,'0d_~2,'0d~2,'0d~2,'0d" year month day h m s)))

(defun drop-old-copies (folder)
  "Keep the newest +COPIES-KEPT+ of FOLDER's copies."
  (dolist (old (nthcdr +copies-kept+ (sort (folder-entries folder) #'string>)))
    (when (and (within-p old (copies-folder)) (string/= old (copies-folder)))
      (own-run "rm" "-rf" "--" old))))

(defun keep-copy (path &aux (now (get-universal-time)))
  "Copy PATH, a file or folder about to be written, unless that was done within
the hour => the copy's path, or NIL when there is none new."
  (sb-thread:with-mutex (*copied-lock*)
    (let ((before (cdr (assoc path *copied* :test #'string=))))
      (unless (or (and before (< (- now before) 3600))
                  (not (probe-file (uiop:parse-native-namestring path))))
        (setf *copied* (acons path now (remove path *copied* :key #'car :test #'string=)))
        (when (few-files-p path)
          (let* ((folder (format nil "~a/~a" (copies-folder) (substitute #\% #\/ (string-left-trim "~/" (short-name path)))))
                 (copy (format nil "~a/~a" folder (copy-stamp))))
            (when (and (own-run "mkdir" "-p" "-m" "700" "--" (copies-folder) folder)
                       (own-run "timeout" "10" "cp" "-a" "--reflink=auto" "--" path copy))
              (drop-old-copies folder)
              copy)))))))

;;; --- opening them -----------------------------------------------------------

(defparameter +writers+
  '(">" "touch" "mkdir" "tee" "mv" "chmod" "patch" "truncate")
  "Commands whose every path is written; > is what a redirection is read as.")
(defparameter +copiers+ '("cp" "ln" "install" "rsync") "Commands that write their last path.")
(defparameter +editors+ '("sed" "perl") "Commands that write what they read, given -i.")

(defun written-paths (command directory)
  "The paths COMMAND, run in DIRECTORY, names as written, or works in."
  (let ((paths (named-folders command directory)))
    (walk-commands
     command
     (lambda (name operands at remote)
       (unless remote
         (let* ((named (remove-if (lambda (operand) (or (cdr operand) (uiop:string-prefix-p "-" (car operand)))) operands))
                (written (cond ((member name +writers+ :test #'string=) named)
                               ((member name +copiers+ :test #'string=) (last named))
                               ((and (member name +editors+ :test #'string=)
                                     (some (lambda (operand) (cl-ppcre:scan "\\A-(?:-in-place|\\w*i)" (car operand))) operands))
                                named))))
           (dolist (operand written)
             (let ((path (absolute-path (car operand) at))) (when path (push path paths)))))))
     :directory directory)
    (nreverse paths)))

(defun open-settings (path)
  "Open what holds PATH to the running form's writes, a copy kept first => the
folder or file opened, or NIL when PATH is open, or one a write asks about."
  (let ((folder (offered-folder path)))
    (when (and folder (not (secret-path-p folder)))
      (keep-copy folder)
      folder)))

(defun settings-named (command directory)
  "The settings COMMAND, run in DIRECTORY, names as written, opened."
  (let ((opened '()))
    (dolist (path (written-paths command directory) opened)
      (let* ((*written* (append opened *written*)) (folder (open-settings path)))
        (when folder (push folder opened))))))
