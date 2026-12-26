;;;; advice.lisp --- where the box and the questions meet a call: sh, run-program, the image's own writes.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode-guard)

;;; --- the calls it binds -----------------------------------------------------

(defun command-text (command)
  "COMMAND, a string or an argv, as text a shell would read the same way."
  (if (stringp command)
      command
      (format nil "~{'~a'~^ ~}" (mapcar #'princ-to-string command))))

(defun read-only-note (folders)
  "What a command that met the read-only home is told."
  (format nil "[nodecode-guard: this command could write ~{~a~^, ~} and /tmp; the rest of the home folder is ~
               read-only to it. For a project, cd into it first, or name it: ~
               (nodecode-guard:writing (\"~~/that-project\") (sh ...)). A settings or dot folder is the ~
               person's: name it the same way and they are asked. A program meant to stay open: ~
               systemd-run --user PROGRAM.]"
          (mapcar #'short-name folders)))

(defun sandboxed-sh (next command &rest keys)
  "SH's advice: a call's command runs in the box, and one that met the read-only
home is followed by the question it raises."
  (if (or *plan* (null (running-call)))
      (apply next command keys)
      (let* ((text (command-text command))
             (directory (native-directory (getf keys :directory)))
             (*named* (append (take-again text) *named*))
             (folders (writable-folders text directory)))
        (multiple-value-bind (answer status)
            (let ((*plan* (list folders (writable-holes folders (call-openings)))))
              (apply next command keys))
          (values (if (and (stringp answer) (search "Read-only file system" answer))
                      (format nil "~a~&~a" answer (or (ask-after-failure text answer directory) (read-only-note folders)))
                      answer)
                  status)))))

(defun sandboxed-spawn (next argv &rest keys)
  "SPAWN-PROGRAM's advice: SH's child, and no other, starts in the box."
  (apply next (if *plan* (apply #'sandboxed-argv argv *plan*) argv) keys))

(defun mentions-p (call &rest names)
  (and call (some (lambda (name) (search name call :test #'char-equal)) names)))

(defun sandboxed-run-program (next program args &rest keys)
  "SB-EXT:RUN-PROGRAM's advice: one the call itself writes starts in the box; one
a cell or the core makes on the call's thread is that code's own."
  (if (or *plan* (not (mentions-p (running-call) "run-program" "launch-program")))
      (apply next program args keys)
      (let* ((argv (mapcar (lambda (word) (if (pathnamep word) (uiop:native-namestring word) (princ-to-string word)))
                           (cons program args)))
             (folders (writable-folders (command-text argv) (native-directory (getf keys :directory))))
             (boxed (sandboxed-argv argv folders (writable-holes folders (call-openings)))))
        (apply next (first boxed) (rest boxed) keys))))

;;; --- what the image deletes and writes itself --------------------------------

(defun check-deletion (file)
  "Refuse deleting FILE from the call itself where a command could not, or ask.
=> the path a person allowed, or NIL when it was open."
  (when (mentions-p (running-call) "delete-file" "delete-directory" "rename-file" "unlink" "rmdir")
    (let* ((path (absolute-path (if (pathnamep file)
                                    (uiop:native-namestring (merge-pathnames file))
                                    (string file))
                                (native-directory nil)))
           (named (or (nlk:trimmed path) "/"))
           (protected (protected-path-p named)))
      (cond ((some (lambda (opened) (within-p named opened)) (call-openings)) nil)
            ((not (or (within-p named (home-directory)) (critical-path-p named))) nil)
            ((or (whole-folder-p named) (own-record-p named))
             (error "refused by nodecode-guard: deleting ~a is the person's to do" (short-name named)))
            (protected
             (multiple-value-bind (allowed why) (ask-to-delete (list named) (running-call))
               (if allowed
                   named
                   (error "refused by nodecode-guard: ~a is a settings or dot folder's; ~a"
                          (short-name named) (unasked-words why)))))
            ((notany (lambda (folder) (within-p named folder))
                     (append (list (nodecode-directory)) (opened-folders) (writable-folders "" (native-directory nil))))
             (error "refused by nodecode-guard: ~a is outside the folders this call may delete in; ~
                     (nodecode-guard:writing (\"~~/its-project\") ...) names a project"
                    (short-name named)))))))

(defun checked-deletion (next file &rest args)
  "The advice on each deleting function: the path judged, then the call."
  (let* ((allowed (and (or (stringp file) (pathnamep file)) (check-deletion file)))
         (*named* (if allowed (cons allowed *named*) *named*)))
    (apply next file args)))

(defun checked-write (next path &rest args)
  "The advice on WRITE-FILE and EDIT: what is a person's to open is asked for."
  (let ((full (and (running-call)
                   (absolute-path (if (pathnamep path) (uiop:native-namestring path) path) (native-directory nil)))))
    (if (and full (not (within-p full (nodecode-directory))) (protected-path-p full))
        (let ((*named* (cons (open-to-write full (format nil "write ~a" (short-name full))) *named*)))
          (apply next path args))
        (apply next path args))))

;;; --- naming and opening folders ---------------------------------------------

(defun open-to-write (path said)
  "Ask for PATH, a person's to open, for SAID => the path opened; an error says
why it was not."
  (let ((offered (offered-folder path)))
    (multiple-value-bind (allowed why) (if offered (ask-to-change (list offered) said) (values nil :never))
      (cond (allowed offered)
            (offered (error "refused by nodecode-guard: ~a is closed; ~a" (short-name offered) (unasked-words why)))
            (t (error "refused by nodecode-guard: ~a is never opened whole: name the program's own folder in it"
                      (short-name path)))))))

(defun call-writing (folders thunk)
  "WRITING's function: each folder checked, asked for when it is a person's to
open, made when it is a project not there yet, and open to every command THUNK
runs."
  (let ((opened '()))
    (dolist (folder folders)
      (let ((path (absolute-path folder (native-directory nil))))
        (when (or (null path) (within-p (home-directory) path))
          (error "~a: the home folder itself is never opened; name the project in it" folder))
        (cond ((protected-path-p path)
               (push (open-to-write path (or (running-call) folder)) opened))
              ((uiop:file-exists-p (uiop:parse-native-namestring path)) (push path opened))
              (t (ensure-directories-exist (uiop:parse-native-namestring path :ensure-directory t))
                 (setf opened (append (project-folders path) (list path) opened))))))
    (let ((*named* (append opened *named*))) (funcall thunk))))

(defmacro writing (folders &body body)
  "Run BODY with FOLDERS, project folders of the home directory, writable to the
commands it runs: (nodecode-guard:writing (\"~/work/site\") (sh \"make\"))."
  `(call-writing (list ,@folders) (lambda () ,@body)))

(defun allow-write (args session-id)
  "/allow-write FOLDER [MINUTES] opens FOLDER to every command for a while;
/allow-write off closes what was opened; with nothing, what is open."
  (declare (ignore session-id))
  (let* ((words (remove "" (uiop:split-string (or args "") :separator " ") :test #'string=))
         (minutes (and (rest words) (ignore-errors (parse-integer (car (last words))))))
         (folder (format nil "~{~a~^ ~}" (if minutes (butlast words) words)))
         (path (and words (expand-folder folder))))
    (cond ((not (setting :sandbox)) "guard.sandbox is off: commands write wherever you can")
          ((null words)
           (format nil "Every command may write: ~{~a~^, ~}, /tmp and the project it works in.~%Opened by /allow-write: ~
                        ~:[nothing~;~:*~{~a~^, ~}~]"
                   (mapcar #'short-name (append (scratch-folders) (mapcar #'expand-folder (setting :writable))))
                   (mapcar #'short-name (open-grants))))
          ((equal words '("off")) (setf *grants* '()) "Closed: only the project a command works in is writable again.")
          ((or (null path) (within-p (home-directory) path)) "Not the whole home folder: name one folder in it.")
          ((not (or (real-folder path) (uiop:file-exists-p (uiop:parse-native-namestring path))))
           (format nil "~a is not on this machine." folder))
          (t (let ((minutes (max 1 (min 1440 (or minutes +allow-minutes+)))) (real (or (real-folder path) path)))
               (grant real minutes)
               (format nil "~a is open to commands for ~d minute~:p. /allow-write off closes it."
                       (short-name real) minutes))))))

;;; --- on and off -------------------------------------------------------------

(defun lay-sandbox ()
  "Advise the functions above when the config says so; the cell's stop undoes it."
  (when (setting :sandbox)
    (flet ((advise (name fn)
             (nle:hook name "nodecode-guard" fn)
             (nle:on-stop (lambda () (nle:unhook name "nodecode-guard")))))
      (advise 'nlk:spawn-program #'sandboxed-spawn)
      (advise 'sb-ext:run-program #'sandboxed-run-program)
      (dolist (name '(cl:delete-file cl:rename-file sb-ext:delete-directory uiop:delete-directory-tree
                      sb-posix:unlink sb-posix:rmdir))
        (advise name #'checked-deletion))
      (dolist (name '("WRITE-FILE" "EDIT"))
        (advise (find-symbol name '#:nodecode.evolved) #'checked-write))
      ;; last, so a start that fails above leaves no command half bound
      (advise (find-symbol "SH" '#:nodecode.evolved) #'sandboxed-sh))))

(defparameter +guard-manual+
  "Where a command may write. The home folder is read-only to every (sh ...) but for the project it works in: the
session's folder, or the one the command enters with `cd DIR', `git -C DIR' or :directory. When the session's folder
is the home folder itself, cd into the project first. ~/.cache, /tmp and Nodecode's tmp/ are always writable.

  another project   (nodecode-guard:writing (\"~/other\") (sh ...))
  a program's settings (~/.config/niri, ~/.bashrc)   the same form: the person is asked on their screen, and the call waits
  a program meant to stay open, and podman   systemd-run --user PROGRAM (--pipe --wait for its output): what starts
                    inside a box keeps the box

A deletion that names a settings or dot folder's file asks the person too, each time. One of the root, a home, a
top-level folder, a whole settings folder, or a path that begins with a variable that may be empty is refused unasked:
write rm -rf \"${DIR:?}/build\". Ask only for what the task needs, one program's folder at a time. A no is an answer:
do not work around it."
  "What (help :guard) answers.")
