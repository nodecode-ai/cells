;;;; sandbox.lisp --- a command's home directory is read-only but for its project.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A rule reads what a command says; this binds what it does. With `sandbox'
;;;; on, every (sh ...) of a call, and every run-program or launch-program the
;;;; call itself writes, runs under bubblewrap: the machine as it is, the
;;;; user's home and every other mounted drive read-only, and these writable:
;;;;
;;;;   scratch     ~/.cache, the package caches, Nodecode's own tmp/
;;;;   the project the folder the command works in, up to its git root: the
;;;;               session's folder, `cd DIR', `git -C DIR', :directory DIR
;;;;   named       (nodecode-guard:writing ("~/other") (sh ...))
;;;;   opened      `writable' in the config, and /allow-write, which a person types
;;;;
;;;; THE HOME DIRECTORY ITSELF IS NEVER WRITABLE, whatever folder a session is
;;;; opened on. The rule every such sandbox starts from -- the folder you are in
;;;; is yours to write -- gives the whole home away to a session opened there.
;;;;
;;;; A child keeps its parent's box: a script, a background job, a program that
;;;; outlives the call. The settings folders (~/.config, ~/.ssh, every other dot
;;;; folder) are a person's to open.
;;;;
;;;; It holds against a mistake, not against intent. What it does not cover: a
;;;; command run on another machine, a program started through the user's service
;;;; manager, a thread the call leaves behind, and files the image writes itself
;;;; other than through the verbs below.

(in-package #:nodecode-guard)

(defvar *plan* nil "The folders the running command may write, while SH runs.")
(defvar *named* '() "The folders WRITING opened around the running form.")
(defvar *grants* '() "((FOLDER . EXPIRES) ...): what /allow-write opened, by universal time.")

(defparameter +allow-minutes+ 60 "How long /allow-write opens a folder when it says no time.")

;;; --- which folders ----------------------------------------------------------

(defun expand-folder (folder)
  "FOLDER, as a config or a person writes it, as an absolute path."
  (absolute-path (string-right-trim "/" folder) (home-directory)))

(defun scratch-folders ()
  "What every command may write: caches, and Nodecode's own tmp/."
  (append (mapcar #'expand-folder '("~/.cache" "~/.npm" "~/.cargo/registry" "~/.cargo/git"))
          (list (format nil "~a/tmp" (nodecode-directory)))))

(defun open-grants (&aux (now (get-universal-time)))
  "The folders /allow-write opened whose time has not passed."
  (loop for (folder . expires) in *grants* when (< now expires) collect folder))

(defun opened-folders ()
  "The folders a person opened: the config's `writable' and the grants."
  (append (mapcar #'expand-folder (setting :writable)) (open-grants)))

(defparameter +nodecode-private+
  '("secrets" "backups" "link" "auth.json" "config.jsonc" "operator-token")
  "What of Nodecode's own home no command writes or deletes.")

(defun protected-path-p (path)
  "Whether PATH is a person's to open: in a dot folder of a home, in a folder
the config protects, or what Nodecode keeps its own records in."
  (cond ((some (lambda (folder) (within-p path folder)) (append (opened-folders) (scratch-folders))) nil)
        ((some (lambda (folder) (within-p path (expand-folder folder))) (setting :protected)) t)
        ((within-p path (nodecode-directory))
         (let ((names (components (subseq path (length (nodecode-directory))))))
           (or (null names)
               (and (member (first names) +nodecode-private+ :test #'string=) t)
               (uiop:string-prefix-p "history.db" (first names))
               (equal '("cells") names))))
        (t (let ((names (under-home path)))
             (and names (char= #\. (char (first names) 0))
                  ;; another account's or machine's caches are as open as ours
                  (not (member (first names) '(".cache" ".npm") :test #'string=))
                  (not (and (equal ".nodecode" (first names)) (equal "tmp" (second names)))))))))

(defun cell-folder-p (path)
  "Whether PATH is one cell's whole folder: a project to work in, whose deletion
takes what the organism learned with it."
  (let ((cells (format nil "~a/cells" (nodecode-directory))))
    (and (within-p path cells) (null (rest (components (subseq path (length cells))))))))

(defun real-folder (path)
  "PATH with its links resolved when it is a folder that is there, or NIL."
  (let ((there (and path (ignore-errors
                          (uiop:directory-exists-p (uiop:parse-native-namestring path :ensure-directory t))))))
    (and there (let ((name (string-right-trim "/" (uiop:native-namestring (truename there)))))
                 (if (string= name "") "/" name)))))

(defun git-folders (folder)
  "FOLDER's git root and, for a worktree, the repository it belongs to; NIL when
FOLDER is in no repository below home."
  (loop with home = (home-directory)
        for at = folder then (subseq at 0 (max 1 (position #\/ at :from-end t)))
        until (within-p home at)
        do (let ((mark (uiop:parse-native-namestring (format nil "~a/.git" at))))
             (cond ((uiop:directory-exists-p (uiop:ensure-directory-pathname mark)) (return (list at)))
                   ((uiop:file-exists-p mark)
                    ;; "gitdir: /repo/.git/worktrees/NAME"
                    (let* ((line (ignore-errors (uiop:read-file-line mark)))
                           (cut (and line (search "/.git/" line)))
                           (start (and line (position #\/ line))))
                      (return (if (and cut start (< start cut))
                                  (list at (subseq line start (+ cut 5)))
                                  (list at)))))))))

(defun project-folders (folder)
  "The folders working in FOLDER opens: its repository, else itself. NIL for the
home directory, a folder above it, and one that is a person's to open."
  (let ((real (real-folder folder)))
    (when (and real (not (within-p (home-directory) real)) (not (protected-path-p real)))
      (remove-if #'protected-path-p (or (git-folders real) (list real))))))

(defun named-folders (command directory)
  "The folders COMMAND, run in DIRECTORY, says it works in."
  (let ((folders (list directory)))
    (walk-commands
     command
     (lambda (name operands at remote)
       (unless remote
         (cond ((member name '("cd" "pushd") :test #'string=) (push at folders))
               ((member name '("git" "make") :test #'string=)
                (loop for (option to) on (mapcar #'car operands)
                      when (and to (string= option "-C")) do (push (absolute-path to at) folders))))))
     :directory directory)
    (remove nil folders)))

(defun writable-folders (command directory)
  "Every folder COMMAND, run in DIRECTORY, may write, the ones that are there;
one inside another is the other's, so a command can delete it."
  (let ((folders (remove-duplicates
                  (remove nil (append (mapcar #'real-folder (append (scratch-folders) (opened-folders) *named*))
                                      (mapcan #'project-folders (named-folders command directory))))
                  :test #'string=)))
    ;; a folder with a mount of its own cannot be removed, busy
    (remove-if (lambda (folder)
                 (some (lambda (other) (and (string/= folder other) (within-p folder other))) folders))
               folders)))

(defun closed-folders (folders)
  "The config's protected folders that lie in one of FOLDERS and were not opened."
  (loop with opened = (opened-folders)
        for folder in (mapcar #'real-folder (mapcar #'expand-folder (setting :protected)))
        when (and folder
                  (some (lambda (open) (within-p folder open)) folders)
                  (notany (lambda (open) (within-p folder open)) opened))
          collect folder))

;;; --- the box ----------------------------------------------------------------

(defun unescaped (field)
  "FIELD of the mounts table with its octal escapes, a space's \\040, read back."
  (cl-ppcre:regex-replace-all "\\\\([0-7]{3})" field
                              (lambda (match digits)
                                (declare (ignore match))
                                (string (code-char (parse-integer digits :radix 8))))
                              :simple-calls t))

(defun mounted-drives ()
  "Where this machine's own and remote drives are mounted, the root left out."
  (sort (remove-duplicates
         (loop for line in (ignore-errors (uiop:read-file-lines #p"/proc/self/mounts"))
               for (source mounted type) = (uiop:split-string line :separator " ")
               for at = (and mounted (unescaped mounted))
               when (and type (string/= at "/")
                         (or (uiop:string-prefix-p "/dev/" source)
                             (member type '("nfs" "nfs4" "cifs" "fuse.sshfs" "fuse.rclone") :test #'string=))
                         (ignore-errors (sb-posix:access at (logior sb-posix:r-ok sb-posix:x-ok)) t))
                 collect at)
         :test #'string=)
        #'< :key #'length))

(defun ssh-binds ()
  "What keeps ssh working and its keys whole: ~/.ssh takes a new file, which is
where a shared connection's socket is made, and every file in it stays as it is."
  (let ((folder (format nil "~a/.ssh" (home-directory))))
    (when (real-folder folder)
      (list* "--bind" folder folder
             (loop for entry in (folder-entries folder)
                   append (list "--ro-bind" entry entry))))))

(defun folder-entries (folder)
  "The regular files and folders in FOLDER, as native names."
  (let ((entries '()))
    (ignore-errors
     (sb-impl::map-directory
      (lambda (path) (push (string-right-trim "/" (uiop:native-namestring path)) entries))
      (uiop:parse-native-namestring folder :ensure-directory t)
      :files t :directories t :classify-symlinks nil))
    (remove-if-not (lambda (entry)
                     (let ((mode (ignore-errors (sb-posix:stat-mode (sb-posix:lstat entry)))))
                       (and mode (member (logand mode sb-posix:s-ifmt) (list sb-posix:s-ifreg sb-posix:s-ifdir)))))
                   (nreverse entries))))

(defun sandboxed-argv (argv folders)
  "ARGV run with home and every drive read-only and FOLDERS writable."
  (let ((box (or (nlk::executable-on-path "bwrap")
                 (error "nodecode-guard: guard.sandbox is on and bubblewrap is not installed, so no command ~
                         runs: install the bubblewrap package, or turn guard.sandbox off")))
        (home (home-directory)))
    (append (list (if (pathnamep box) (uiop:native-namestring box) box) "--dev-bind" "/" "/")
            (loop for drive in (mounted-drives) append (list "--ro-bind" drive drive))
            (list "--ro-bind" home home)
            (ssh-binds)
            (loop for folder in (sort (copy-list folders) #'< :key #'length)
                  append (list "--bind" folder folder))
            (loop for folder in (closed-folders folders) append (list "--ro-bind" folder folder))
            ;; In a user namespace the system's own files are nobody's, and ssh
            ;; refuses to read an included config that is not root's.
            (when (real-folder "/etc/ssh/ssh_config.d") (list "--tmpfs" "/etc/ssh/ssh_config.d"))
            (list "--")
            argv)))

;;; --- the calls it binds -----------------------------------------------------

(defun running-call ()
  "The text of the evaluation running on this thread, or NIL outside one."
  ;; Read by name: the variable is the core's own, not one it exports.
  (let* ((variable (find-symbol "*CURRENT-EXEC-PROCESS*" '#:nodecode.evolved))
         (reader (find-symbol "EXEC-PROCESS-COMMAND" '#:nodecode.evolved))
         (process (and variable (boundp variable) (symbol-value variable))))
    (when process
      (or (and reader (fboundp reader) (ignore-errors (funcall reader process))) ""))))

(defun session-directory ()
  "The running session's folder, or this process's own."
  (let ((reader (find-symbol "AMBIENT-SESSION-DIRECTORY" '#:nodecode.evolved)))
    (or (and reader (ignore-errors (funcall reader))) (uiop:native-namestring (uiop:getcwd)))))

(defun native-directory (directory)
  (let ((folder (or directory (session-directory))))
    (absolute-path (if (pathnamep folder) (uiop:native-namestring folder) folder) (home-directory))))

(defun command-text (command)
  "COMMAND, a string or an argv, as text a shell would read the same way."
  (if (stringp command)
      command
      (format nil "~{'~a'~^ ~}" (mapcar #'princ-to-string command))))

(defun short-name (path)
  (let ((home (home-directory)))
    (if (within-p path home) (concatenate 'string "~" (subseq path (length home))) path)))

(defun read-only-note (folders)
  "What a command that met the read-only home is told."
  (format nil "[nodecode-guard: this command could write ~{~a~^, ~} and /tmp; the rest of the home folder is ~
               read-only to it. For a project, cd into it first, or name it: ~
               (nodecode-guard:writing (\"~~/that-project\") (sh ...)). A settings or dot folder is the ~
               person's to open: ask them to type /allow-write FOLDER. A program meant to stay open: ~
               systemd-run --user PROGRAM.]"
          (mapcar #'short-name folders)))

(defun sandboxed-sh (next command &rest keys)
  "SH's advice: a call's command runs in the box."
  (if (or *plan* (null (running-call)))
      (apply next command keys)
      (let ((*plan* (writable-folders (command-text command) (native-directory (getf keys :directory)))))
        (multiple-value-bind (answer status) (apply next command keys)
          (values (if (and (stringp answer) (search "Read-only file system" answer))
                      (format nil "~a~&~a" answer (read-only-note *plan*))
                      answer)
                  status)))))

(defun sandboxed-spawn (next argv &rest keys)
  "SPAWN-PROGRAM's advice: SH's child, and no other, starts in the box."
  (apply next (if *plan* (sandboxed-argv argv *plan*) argv) keys))

(defun mentions-p (call &rest names)
  (and call (some (lambda (name) (search name call :test #'char-equal)) names)))

(defun sandboxed-run-program (next program args &rest keys)
  "SB-EXT:RUN-PROGRAM's advice: one the call itself writes starts in the box; one
a cell or the core makes on the call's thread is that code's own."
  (if (or *plan* (not (mentions-p (running-call) "run-program" "launch-program")))
      (apply next program args keys)
      (let* ((argv (mapcar (lambda (word) (if (pathnamep word) (uiop:native-namestring word) (princ-to-string word)))
                           (cons program args)))
             (boxed (sandboxed-argv argv (writable-folders (command-text argv)
                                                           (native-directory (getf keys :directory))))))
        (apply next (first boxed) (rest boxed) keys))))

;;; --- what the image deletes and writes itself --------------------------------

(defun check-deletion (file)
  "Refuse deleting FILE from the call itself where a command could not."
  (when (mentions-p (running-call) "delete-file" "delete-directory" "rename-file" "unlink" "rmdir")
    (let* ((path (absolute-path (if (pathnamep file)
                                    (uiop:native-namestring (merge-pathnames file))
                                    (string file))
                                (native-directory nil)))
           (named (or (nlk:trimmed path) "/")))
      (when (and (or (within-p named (home-directory)) (critical-path-p named))
                 (or (critical-path-p named)
                     (protected-path-p named)
                     (not (some (lambda (folder) (within-p named folder))
                                (cons (nodecode-directory) (writable-folders "" (native-directory nil)))))))
        (error "refused by nodecode-guard: ~a is outside the folders this call may delete in; ~
                (nodecode-guard:writing (\"~~/its-project\") ...) names a project, and a settings or dot ~
                folder is the person's to open: ask them to type /allow-write FOLDER"
               (short-name named))))))

(defun checked-deletion (next file &rest args)
  "The advice on each deleting function: the path judged, then the call."
  (when (or (stringp file) (pathnamep file)) (check-deletion file))
  (apply next file args))

(defun checked-write (next path &rest args)
  "The advice on WRITE-FILE and EDIT: a folder that is a person's to open."
  (when (running-call)
    (let ((full (absolute-path (if (pathnamep path) (uiop:native-namestring path) path) (native-directory nil))))
      (when (and full (not (within-p full (nodecode-directory))) (protected-path-p full))
        (error "refused by nodecode-guard: ~a is a settings or dot folder, the person's to open: ask them to ~
                type /allow-write ~a"
               (short-name full) (short-name (subseq full 0 (max 1 (position #\/ full :from-end t))))))))
  (apply next path args))

;;; --- naming and opening folders ---------------------------------------------

(defun call-writing (folders thunk)
  "WRITING's function: each folder checked, made when it is not there, and open
to every command THUNK runs."
  (let ((opened '()))
    (dolist (folder folders)
      (let ((path (absolute-path folder (native-directory nil))))
        (when (or (null path) (within-p (home-directory) path))
          (error "~a: the home folder itself is never opened; name the project in it" folder))
        (when (protected-path-p path)
          (error "~a is a settings or dot folder, the person's to open: ask them to type /allow-write ~a"
                 folder (short-name path)))
        (ensure-directories-exist (uiop:parse-native-namestring path :ensure-directory t))
        (setf opened (append (project-folders path) (list path) opened))))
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
          ((null (real-folder path)) (format nil "~a is no folder on this machine." folder))
          (t (let ((minutes (max 1 (min 1440 (or minutes +allow-minutes+)))) (real (real-folder path)))
               (setf *grants* (acons real (+ (get-universal-time) (* 60 minutes))
                                     (remove real *grants* :key #'car :test #'string=)))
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
  a dot or settings folder (~/.config, ~/.ssh, ~/.local ...)   the person's: ask them to type /allow-write FOLDER
  a program meant to stay open, and podman   systemd-run --user PROGRAM (--pipe --wait for its output): what starts
                    inside a box keeps the box

A deletion is refused before it runs when any path it names is the root, a home, a top-level or a protected folder,
or begins with a variable that may be empty: write rm -rf \"${DIR:?}/build\". A refusal is not a thing to work
around: say what you wanted to delete and let the person decide."
  "What (help :guard) answers.")
