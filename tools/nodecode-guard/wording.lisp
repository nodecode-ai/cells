;;;; wording.lisp --- a question in one plain line, and the facts beneath it.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A person answers in a second or two, so a question is one line: what would
;;;; happen, to what and where, a short note, and answers that say what they do.
;;;;
;;;;   Delete 14 folders from kitty?       212 KB, no undo    Keep, Delete
;;;;   Change your SSH config?             opens ~/.ssh       Deny, For 1 hour, Allow once
;;;;   Discard uncommitted work in site?   3 files, no undo   Keep, Discard
;;;;
;;;; What the line leaves out goes along as the question's facts: each path with
;;;; its size, the command, what a yes opens. The shell and the desktop app show
;;;; them when the person asks for them. The core's board carries a title, a detail
;;;; and choices, so the facts are laid on it as it is sent (WITH-FACTS); a surface
;;;; that knows nothing of them has the same in words, in the detail.
;;;;
;;;; A question here is a plist: :BEFORE, :SUBJECT and :AFTER are its line, the
;;;; subject being what a press opens; :NOTE; :YES and :NO name the answers; :DANGER
;;;; when a yes cannot be taken back; :ITEMS ((NAME . SIZE) ...) and :MORE, how many
;;;; it leaves out; :ABOUT, a sentence; :COMMAND.

(in-package #:nodecode-guard)

;; an answer goes back as one of these, whatever a question calls it
(defparameter +allow-once+ "Allow once" "The answer that opens a path, or runs a command, this one time.")
(defparameter +allow-hour+ "Allow for 1 hour" "The answer that opens a folder to every agent for an hour.")
(defparameter +deny+ "Deny" "The answer that refuses.")

(defparameter +called-secrets+
  '(("~/.ssh" . "SSH folder") ("~/.gnupg" . "GPG keys") ("~/.password-store" . "password store")
    ("~/.local/share/keyrings" . "saved passwords") ("~/.local/share/kwalletd" . "KDE wallet")
    ("~/.aws" . "AWS login") ("~/.azure" . "Azure login") ("~/.kube" . "Kubernetes login")
    ("~/.docker" . "Docker login") ("~/.netrc" . "saved logins") ("~/.git-credentials" . "saved Git logins")
    ("~/.config/gcloud" . "Google Cloud login") ("~/.config/gh" . "GitHub login")
    ("~/.mozilla" . "Firefox profile") ("~/.thunderbird" . "Thunderbird profile") ("~/.zen" . "Zen profile")
    ("~/.librewolf" . "LibreWolf profile") ("~/.floorp" . "Floorp profile")
    ("~/.chrome-cdp-profile" . "Chrome profile") ("~/.config/google-chrome" . "Chrome profile")
    ("~/.config/chromium" . "Chromium profile") ("~/.config/BraveSoftware" . "Brave profile")
    ("~/.config/microsoft-edge" . "Edge profile") ("~/.config/vivaldi" . "Vivaldi profile")
    ("~/.electrum" . "Electrum wallet") ("~/.bitcoin" . "Bitcoin wallet") ("~/.bitmonero" . "Monero data")
    ("~/.ethereum" . "Ethereum wallet") ("~/.foundry" . "Foundry keys") ("~/.config/solana" . "Solana keys")
    ("~/.local/share/solana" . "Solana data") ("~/.config/Ledger Live" . "Ledger Live data")
    ("~/.config/Exodus" . "Exodus wallet"))
  "Where keys, wallets and signed-in browsers are kept, and what each is called.")

;;; --- small words ------------------------------------------------------------

(defun last-name (path) (or (first (last (components path))) path))

(defun clip-name (name &optional (limit 40))
  "NAME, its middle left out when it is longer than LIMIT."
  (if (<= (length name) limit)
      name
      (format nil "~a~a~a" (subseq name 0 (- limit 13)) (code-char #x2026) (subseq name (- (length name) 12)))))

(defun size-words (bytes)
  "BYTES as a person reads a size: 340 bytes, 1.4 KB, 212 KB."
  (if (< bytes 1000)
      (format nil "~d byte~:p" bytes)
      (loop for (unit . more) on '("KB" "MB" "GB" "TB")
            for tenths = (round bytes 100) then (round tenths 1000)
            when (or (< tenths 9995) (null more))
              return (if (and (< tenths 100) (plusp (mod tenths 10)))
                         (format nil "~d.~d ~a" (floor tenths 10) (mod tenths 10) unit)
                         (format nil "~:d ~a" (round tenths 10) unit)))))

(defun listed-words (words)
  "WORDS in a row: `a', `a and b', `a, b and c'."
  (format nil "~{~a~#[~; and ~:;, ~]~}" words))

(defun clipped (text &optional (limit 1500))
  "TEXT, cut at LIMIT characters."
  (if (> (length text) limit) (concatenate 'string (subseq text 0 limit) " ...") text))

(defun file-there-p (path) (and (uiop:file-exists-p (uiop:parse-native-namestring path)) t))

;;; --- where a path is --------------------------------------------------------

(defun secret-called (names)
  "What +CALLED-SECRETS+ calls the folder NAMES, a path's below its home, is in
=> (values CALLED DEPTH), or NIL."
  (loop for (folder . called) in +called-secrets+
        for own = (components (subseq folder 2))
        when (and (<= (length own) (length names)) (equal own (subseq names 0 (length own))))
          return (values called (length own))))

(defun parent-called (path)
  "What the folder PATH is in is called after `from'."
  (let ((names (under-home path)))
    (cond ((equal '(".config") (butlast names)) "your settings")
          ((equal 1 (length names)) "your home folder")
          (t (short-name (parent-folder path))))))

(defun place-of (path)
  "The program, key store or folder PATH belongs to => (values FOLDER WHOLE PART):
where it is, what all of it is called after `your', and its name after `from'."
  (let* ((names (under-home path))
         (root (subseq path 0 (- (length path) (loop for name in names sum (1+ (length name))))))
         (listed (find-if (lambda (folder) (within-p path folder)) (mapcar #'expand-folder (setting :protected))))
         (depth (cond ((equal ".config" (first names)) 2) ((equal ".local" (first names)) 3) (t 1))))
    (flet ((folder (depth) (format nil "~a~{/~a~}" root (subseq names 0 depth))))
      (multiple-value-bind (called deep) (secret-called names)
        (cond (called (values (folder deep) called (format nil "your ~a" called)))
              (listed (values listed (format nil "~a folder" (last-name listed)) (last-name listed)))
              ((and (equal ".nodecode" (first names)) (equal "cells" (second names)) (third names))
               (values (folder 3) (format nil "~a cell" (third names)) (format nil "the ~a cell" (third names))))
              ;; a file beside the programs' folders is no program's
              ((or (< (length names) depth) (and (= (length names) depth) (file-there-p path)))
               (let ((folder (parent-folder path))) (values folder (last-name folder) (parent-called path))))
              (t (let ((name (string-left-trim "." (nth (1- depth) names))))
                   (values (folder depth) (format nil "~a ~:[settings~;data~]" name (= depth 3)) name))))))))

;;; --- a deletion -------------------------------------------------------------

(defparameter +items-shown+ 60 "The most paths a question lists.")

(defun disk-use (&rest arguments)
  "What du says of ARGUMENTS within three seconds, as ((PATH . BYTES) ...)."
  (let* ((*own-run* t) (output (ignore-errors
                                ;; unbuffered: what it had counted when its time ran out is kept
                                (uiop:run-program (list* "timeout" "3" "stdbuf" "-o0" "du" "-0b" arguments)
                                                  :output :string :error-output nil :ignore-error-status t))))
    (loop for line in (uiop:split-string (or output "") :separator (list (code-char 0)))
          for tab = (position #\Tab line)
          for bytes = (and tab (parse-integer line :end tab :junk-allowed t))
          when bytes collect (cons (subseq line (1+ tab)) bytes))))

(defun counted (paths)
  (let ((folders (count-if #'real-folder paths)) (count (length paths)))
    (format nil "~:d ~a" count (cond ((= folders count) "folders") ((every #'file-there-p paths) "files") (t "items")))))

(defun deletion-items (paths)
  "What deleting PATHS takes => (values ITEMS MORE BYTES ABOUT): each path, or what
is in the one folder there is, with its size; how many are left out; the size of
all, NIL when it was not found; and the folder they are in."
  (let* ((one (and (null (rest paths)) (real-folder (first paths)) (first paths)))
         (sizes (if one
                    (disk-use "-a" "--max-depth=1" one)
                    (apply #'disk-use "-s" (subseq paths 0 (min 200 (length paths))))))
         (inside (and one (sort (remove one sizes :key #'car :test #'string=) #'> :key #'cdr)))
         (named (or inside (mapcar (lambda (path) (or (assoc path sizes :test #'string=) (list path))) paths)))
         (folders (remove-duplicates (mapcar (lambda (entry) (parent-folder (car entry))) named) :test #'string=))
         (shown (subseq named 0 (min +items-shown+ (length named)))))
    (values (loop for (path . bytes) in shown
                  collect (cons (if (rest folders) (short-name path) (last-name path)) (and bytes (size-words bytes))))
            (- (length named) (length shown))
            (cond (one (cdr (assoc one sizes :test #'string=)))
                  ((and sizes (= (length sizes) (count-if (lambda (path) (or (real-folder path) (file-there-p path))) paths)))
                   (reduce #'+ sizes :key #'cdr)))
            (and (null (rest folders)) (format nil "In ~a" (short-name (first folders)))))))

(defun deletion-question (paths said)
  "The question whether PATHS may be deleted, SAID being what would do it."
  (let* ((path (first paths)) (away (search "/~" path)) (name (clip-name (last-name path)))
         (parts (remove-duplicates (loop for path in paths
                                         collect (multiple-value-bind (folder whole part) (place-of path)
                                                   (declare (ignore whole))
                                                   ;; all of a program's settings are not from it
                                                   (if (string= folder path) (parent-called path) part)))
                                   :test #'string= :from-end t))
         (after (format nil " from ~a~:[~; on another machine~]?"
                        (if (cddr parts) (format nil "~d places" (length parts)) (listed-words parts)) away)))
    (multiple-value-bind (folder whole) (place-of path)
      (multiple-value-bind (items more bytes about) (deletion-items paths)
        (append (cond ((rest paths) (list :before "Delete " :subject (counted paths) :after after))
                      ((string= folder path)
                       (list :before "Delete your " :subject whole :after (if away " on another machine?" "?")))
                      ((real-folder path) (list :before "Delete the " :subject name :after (format nil " folder~a" after)))
                      (t (list :before "Delete " :subject name :after after)))
                (list :note (format nil "~@[~a, ~]no undo" (and bytes (size-words bytes)))
                      :yes "Delete" :no "Keep" :danger t :items items :more more
                      :about (if away "It is on another machine, so its size is not known here." about)
                      :command said))))))

;;; --- a change to what holds keys --------------------------------------------

(defun ssh-config-only-p (said)
  "Whether SAID names ~/.ssh/config and nothing else in ~/.ssh."
  (loop with found = nil
        for at = (search ".ssh" said) then (search ".ssh" said :start2 (1+ at))
        while at
        do (let ((end (+ at 11)))
             (if (and (eql (search ".ssh/config" said :start2 at) at)
                      (or (>= end (length said)) (find (char said end) '(#\Space #\Newline #\Tab #\" #\' #\; #\) #\& #\|))))
                 (setf found t)
                 (return nil)))
        finally (return found)))

(defun change-question (folders said)
  "The question whether FOLDERS may be written by SAID."
  (let* ((called (nth-value 1 (place-of (first folders)))) (opened (listed-words (mapcar #'short-name folders)))
         (whole (if (and (equal "SSH folder" called) (ssh-config-only-p said)) "SSH config" called)))
    (append (if (rest folders)
                (list :before "Change your " :subject whole :after (format nil " and ~d more place~:p?" (1- (length folders))))
                (list :before "Change your " :subject whole :after "?"))
            (list :note (format nil "opens ~a" opened) :yes +allow-once+ :no +deny+ :hour "For 1 hour"
                  :about (format nil "Allow once opens ~a to this command alone, For 1 hour to every agent. It could also delete files there."
                                 opened)
                  :command said))))

;;; --- any other command a rule stops -----------------------------------------

(defparameter +rule-questions+
  '(("git-reset-hard" ("Discard " "uncommitted work" " in ~a?") "Discard" :changed)
    ("git-discard" ("Discard " "all changes" " in ~a?") "Discard" :changed)
    ("git-clean" ("Delete " "untracked files" " in ~a?") "Delete" :untracked)
    ("git-push-force" ("Force push " "~a" "?") "Force push")
    ("host-power" ("" "Restart or shut down" " this computer?") "Do it" :power)
    ("curl-pipe-shell" ("Run " "a script" " straight from the internet?") "Run")
    ("world-writable" ("Let " "every user" " change these files?") "Allow")
    ("privilege" ("Run " "this command" " as root?") "Run")
    ("mkfs" ("Format " "a disk" "?") "Format" :disk)
    ("dd-to-device" ("Write over " "a disk" "?") "Write" :disk)
    ("redirect-device" ("Write over " "a disk" "?") "Write" :disk))
  "What each rule is asked as: (RULE (BEFORE SUBJECT AFTER) YES DANGER), ~a the
project git works in, DANGER what a yes loses.")

(defun git-project (command directory)
  "The folder the last git of COMMAND, run in DIRECTORY, works in, or NIL when
that is another machine's."
  (let ((found nil))
    (walk-commands
     command
     (lambda (name operands at remote)
       (when (string= name "git")
         (let ((to (second (member "-C" (mapcar #'car operands) :test #'string=))))
           (setf found (and (not remote) (if to (absolute-path to at) at))))))
     :directory directory)
    (let ((real (and found (real-folder found)))) (and real (or (first (git-folders real)) real)))))

(defun git-uncommitted (folder kind)
  "The paths in FOLDER git has not kept: the :UNTRACKED ones, or those :CHANGED =>
(values PATHS KNOWN-P)."
  (let ((output (and folder (own-run "timeout" "2" "git" "--no-optional-locks" "-C" folder "status" "--porcelain"))))
    (values (loop for line in (uiop:split-string (or output "") :separator '(#\Newline))
                  when (and (> (length line) 3) (eq (eq kind :untracked) (uiop:string-prefix-p "??" line)))
                    collect (subseq line 3))
            (and output t))))

(defun short-command (command)
  "COMMAND when it is one short line, for a note."
  (and (<= (length command) 48) (not (find #\Newline command)) command))

(defun rule-question (rule reason command directory)
  "The question whether COMMAND, run in DIRECTORY and stopped by RULE for REASON,
may run."
  (destructuring-bind (line yes &optional danger)
      (or (rest (assoc rule +rule-questions+ :test #'string=)) '(("Run " "this command" "?") "Run"))
    (let* ((git (uiop:string-prefix-p "git-" rule)) (folder (and git (git-project command directory)))
           (project (if folder (last-name folder) "a project on another machine")))
      (multiple-value-bind (paths known) (and (member danger '(:changed :untracked)) (git-uncommitted folder danger))
        (destructuring-bind (before subject after) (mapcar (lambda (words) (format nil words project)) line)
          (let ((shown (subseq paths 0 (min +items-shown+ (length paths)))))
            (list :before before :subject subject :after after :yes yes :danger (and danger t)
                  :no (if (member danger '(:changed :untracked)) "Keep" +deny+)
                  :note (cond ((and known paths) (format nil "~:d file~:p, no undo" (length paths)))
                              (known "there is none now")
                              ((member danger '(:changed :untracked :disk)) "no undo")
                              ((assoc rule +rule-questions+ :test #'string=) (short-command command))
                              (t reason))
                  :items (mapcar #'list shown) :more (- (length paths) (length shown))
                  :about (and folder (format nil "In ~a" (short-name folder)))
                  :command command)))))))

;;; --- the line, the words, the facts -----------------------------------------

(defun question-line (question)
  (format nil "~a~a~a" (getf question :before) (getf question :subject) (getf question :after)))

(defun question-words (question)
  "QUESTION's facts as text, for a surface that has no list of its own."
  (let* ((items (getf question :items)) (first (subseq items 0 (min 6 (length items))))
         (more (+ (or (getf question :more) 0) (- (length items) (length first)))))
    (format nil "~@[~a~%~]~:{~a~@[, ~a~]~%~}~@[and ~:d more~%~]~@[~a~%~]~%~a"
            (getf question :note) (mapcar (lambda (item) (list (car item) (cdr item))) first)
            (and (plusp more) more) (getf question :about) (clipped (getf question :command)))))

(defun question-facts (question seconds)
  "QUESTION as the board carries it: what a surface draws its line and its list from."
  (let ((labels (nlk:make-json-object +allow-once+ (getf question :yes) +deny+ (getf question :no))))
    (when (getf question :hour) (setf (gethash +allow-hour+ labels) (getf question :hour)))
    (nlk:json-object "before" (getf question :before) "subject" (getf question :subject) "after" (getf question :after)
                     "note" (or (getf question :note) "") "danger" (and (getf question :danger) t) "seconds" seconds "labels" labels
                     "items" (map 'vector (lambda (item) (nlk:json-object "name" (car item) "size" (or (cdr item) "")))
                                  (getf question :items))
                     "more" (or (getf question :more) 0) "about" (or (getf question :about) "")
                     "command" (clipped (getf question :command) 4000))))

(defvar *facts* '() "((SESSION TITLE DETAIL) . FACTS) for each question of the guard's that waits.")
(defvar *facts-lock* (sb-thread:make-mutex :name "nodecode-guard facts"))

(defun call-with-facts (key facts thunk)
  "THUNK, which asks the question KEY names, with FACTS on the board for as long."
  (let ((entry (cons key facts)))
    (sb-thread:with-mutex (*facts-lock*) (push entry *facts*))
    (unwind-protect (funcall thunk)
      (sb-thread:with-mutex (*facts-lock*) (setf *facts* (remove entry *facts*))))))

(defun with-facts (next)
  "QUESTIONS-PAYLOAD's advice: the guard's questions carry their facts."
  (let ((payload (funcall next)))
    ;; a question without its facts is still asked: its words are in the detail
    (ignore-errors
     (loop for question across (gethash "questions" payload)
           for facts = (cdr (assoc (list (gethash "session_id" question) (gethash "title" question) (gethash "detail" question))
                                   *facts* :test #'equal))
           when facts do (setf (gethash "facts" question) facts)))
    payload))

;; a core released before the question board has nothing to lay them on, and
;; hooking a function it lacks would keep the guard from loading
(when (fboundp 'nodecode.evolved::questions-payload)
  (nle:hook 'nodecode.evolved::questions-payload "nodecode-guard" #'with-facts))
