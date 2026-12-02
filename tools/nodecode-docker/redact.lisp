;;;; redact.lisp --- what a Docker object would give away, taken out.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Docker hands back secrets in plain text in more places than Env: a
;;;; command line's --password=..., a health check's curl -H "Authorization:
;;;; Bearer ...", a database URL's user:password@, a label or a volume
;;;; option that holds a credential. Three layers take them out:
;;;;   - every Env value of an inspected container or image is replaced by
;;;;     [redacted], its name kept, except a short list of names that never
;;;;     carry one (PATH, HOME, LANG, TZ, *_VERSION ...);
;;;;   - every string of an inspected object, every command line ps shows
;;;;     and every log line passes REDACT-TEXT: the value after a credential's
;;;;     name (password=, token:, --api-key ...), a URL's password and a
;;;;     Bearer or Basic token become [redacted];
;;;;   - a container's logs also have the values of its own credential
;;;;     variables (DB_PASSWORD, API_TOKEN ...) scrubbed wherever they appear.

(in-package #:nodecode-docker)

(defparameter +credential-words+
  '("PASS" "SECRET" "TOKEN" "KEY" "AUTH" "CRED" "COOKIE" "SESSION" "PRIVATE" "SIGNATURE" "SALT" "DSN")
  "A name holding one of these, compared without case, names a credential.")

(defparameter +plain-env-names+
  '("PATH" "HOME" "HOSTNAME" "LANG" "LANGUAGE" "LC_ALL" "TERM" "TZ" "PWD" "SHLVL" "USER")
  "Environment variables whose value is shown by inspect: they never carry a
credential. A name ending in _VERSION is shown too, unless it also names a
credential.")

(defun credential-name-p (name)
  "True when NAME (a variable, flag, label or option name) names a
credential: it holds one of +CREDENTIAL-WORDS+, or ends in PWD and is not
PWD itself."
  (let ((upper (string-upcase (string-left-trim "-" (or name "")))))
    (or (some (lambda (word) (search word upper)) +credential-words+)
        (and (> (length upper) 3) (uiop:string-suffix-p upper "PWD")))))

(defun plain-env-name-p (name)
  "True when the variable NAME's value may be shown."
  (let ((upper (string-upcase name)))
    (and (not (credential-name-p upper))
         (or (member upper +plain-env-names+ :test #'string=)
             (uiop:string-suffix-p upper "_VERSION")))))

(defun redact-env-entry (entry)
  "ENTRY, NAME=VALUE, with VALUE replaced by [redacted] unless NAME is
plain or VALUE is empty."
  (let ((equals (and (stringp entry) (position #\= entry))))
    (cond ((not (stringp entry)) entry)
          ((null equals) entry)
          ((= equals (1- (length entry))) entry)
          ((plain-env-name-p (subseq entry 0 equals)) entry)
          (t (format nil "~a=[redacted]" (subseq entry 0 equals))))))

(defun name-char-p (c)
  "True for a character a variable, flag or header name may hold."
  (or (alphanumericp c) (find c "_.-")))

(defun blank-char-p (c)
  "True for a space or a tab."
  (member c '(#\Space #\Tab)))

(defun skip-blanks (text start)
  "The first position at or after START in TEXT that is no space or tab."
  (or (position-if-not #'blank-char-p text :start start) (length text)))

(defun value-end (text start &optional quote)
  "Where the value opening at START in TEXT ends. Inside QUOTE (the quote
character that opened it) the value runs to the matching quote no backslash
escapes, or the line's end, blanks and all; otherwise it ends at a blank, a
quote or one of & ; , ) ] } >. A value already [redacted] ends after it."
  (cond ((and (<= (+ start 10) (length text)) (string= "[redacted]" text :start2 start :end2 (+ start 10)))
         (+ start 10))
        (quote
         (loop for i from start below (length text)
               for c = (char text i)
               when (or (member c '(#\Newline #\Return))
                        (and (char= c quote) (not (and (> i start) (char= #\\ (char text (1- i)))))))
                 return i
               finally (return (length text))))
        (t
         (or (position-if (lambda (c) (or (member c '(#\Space #\Tab #\Newline #\Return)) (find c "\"'&;,)]}>")))
                          text :start start)
             (length text)))))

(defun quoted-value-end (text start)
  "Where the value at START in TEXT ends, and where it opens: past one
opening quote, to its matching quote; else to VALUE-END's stop.
=> (values OPEN END)."
  (if (and (< start (length text)) (find (char text start) "\"'"))
      (values (1+ start) (value-end text (1+ start) (char text start)))
      (values start (value-end text start))))

(defun redact-userinfo (text)
  "TEXT with the password of every scheme://user:password@ replaced."
  (with-output-to-string (stream)
    (loop with start = 0
          for mark = (search "://" text :start2 start)
          do (if (null mark)
                 (progn (write-string text stream :start start) (loop-finish))
                 (let* ((from (+ mark 3))
                        (end (or (position-if (lambda (c) (or (find c "/?#\"'") (member c '(#\Space #\Tab #\Newline #\Return))))
                                              text :start from)
                                 (length text)))
                        (at (position #\@ text :start from :end end :from-end t))
                        (colon (and at (position #\: text :start from :end at))))
                   (if (and colon (< (1+ colon) at))
                       (progn (write-string text stream :start start :end (1+ colon))
                              (write-string "[redacted]" stream)
                              (setf start at))
                       (progn (write-string text stream :start start :end from)
                              (setf start from))))))))

(defun redact-named (text)
  "TEXT with the value after every credential's name replaced: NAME=VALUE,
NAME: VALUE, \"NAME\": \"VALUE\" (a quoted value whole, blanks and all), and
the token after Bearer, Basic, Token or Digest in such a value."
  (with-output-to-string (stream)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (if (not (or (char= c #\=) (char= c #\:)))
                     (progn (write-char c stream) (incf i))
                     ;; the name: the run of name characters before C, past one closing quote
                     (let* ((name-end (if (and (> i 0) (find (char text (1- i)) "\"'")) (1- i) i))
                            (name-start (let ((j name-end))
                                          (loop while (and (> j 0) (name-char-p (char text (1- j)))) do (decf j))
                                          j))
                            (name (subseq text name-start name-end)))
                       (write-char c stream)
                       (incf i)
                       (when (and (plusp (length name)) (credential-name-p name)
                                  ;; not a URL's scheme://
                                  (not (and (char= c #\:) (< (1+ i) n) (char= #\/ (char text i)) (char= #\/ (char text (1+ i))))))
                         ;; blanks after a colon
                         (when (char= c #\:)
                           (let ((next (skip-blanks text i)))
                             (write-string text stream :start i :end next)
                             (setf i next)))
                         (multiple-value-bind (open end) (quoted-value-end text i)
                           (write-string text stream :start i :end open)
                           (when (> end open)
                             (let ((scheme (subseq text open end)))
                               (write-string "[redacted]" stream)
                               (setf i end)
                               (when (and (member scheme '("Bearer" "Basic" "Token" "Digest") :test #'string-equal)
                                          (< i n) (blank-char-p (char text i)))
                                 (let ((from (skip-blanks text i)))
                                   (write-string text stream :start i :end from)
                                   (setf i from)
                                   (let ((end (value-end text i)))
                                     (when (> end i)
                                       (write-string "[redacted]" stream)
                                       (setf i end))))))))))))))))

(defun redact-flags (text)
  "TEXT with the word after every bare credential flag replaced: -NAME VALUE
or --NAME VALUE where NAME names a credential (--requirepass s3cr3t,
--api-key tok, -password 'a phrase'); a quoted value is replaced whole, and
a next word that opens with a dash is another flag, left as it is."
  (with-output-to-string (stream)
    (let ((i 0) (n (length text)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (if (not (and (char= c #\-)
                               (or (= i 0) (member (char text (1- i)) '(#\Space #\Tab #\Newline #\Return #\" #\' #\[ #\,)))))
                     (progn (write-char c stream) (incf i))
                     (let* ((name-start (or (position-if-not (lambda (c) (char= c #\-)) text :start i) n))
                            (name-end (or (position-if-not #'name-char-p text :start name-start) n))
                            (name (subseq text name-start name-end)))
                       (write-string text stream :start i :end name-end)
                       (setf i name-end)
                       (when (and (plusp (length name)) (<= (- name-start i) 2) (credential-name-p name)
                                  (< i n) (blank-char-p (char text i)))
                         (let ((from (skip-blanks text i)))
                           (when (and (< from n) (char/= #\- (char text from)))
                             (multiple-value-bind (open end) (quoted-value-end text from)
                               (when (> end open)
                                 (write-string text stream :start i :end open)
                                 (write-string "[redacted]" stream)
                                 (setf i end)))))))))))))

(defun redact-bearer (text)
  "TEXT with the word after every standalone Bearer or Basic replaced, past
any number of blanks."
  (with-output-to-string (stream)
    (loop with start = 0
          for bearer = (search "Bearer" text :start2 start :test #'char-equal)
          for basic = (search "Basic" text :start2 start :test #'char-equal)
          for at = (if (and bearer basic) (min bearer basic) (or bearer basic))
          while at
          do (let* ((word-end (+ at (if (eql at bearer) 6 5)))
                    (from (skip-blanks text word-end))
                    (end (if (> from word-end) (value-end text from) from)))
               (write-string text stream :start start :end from)
               (when (> end from) (write-string "[redacted]" stream))
               (setf start (max end from)))
          finally (write-string text stream :start start))))

(defun redact-text (text)
  "TEXT with every credential the four patterns know replaced by
[redacted]: a URL's password, the value after a credential's name, the
word after a bare credential flag, and a Bearer or Basic token."
  (if (and (stringp text) (plusp (length text)))
      (redact-bearer (redact-flags (redact-named (redact-userinfo text))))
      (or text "")))

(defun redact-args (args)
  "ARGS, a command line as a list of strings, each passed through
REDACT-TEXT, and the word after a bare credential flag (--password VALUE,
--token VALUE) replaced too."
  (loop for (arg next) on args
        for previous = nil then current
        for current = arg
        collect (cond ((not (stringp arg)) arg)
                      ((and (stringp previous) (uiop:string-prefix-p "-" previous)
                            (not (find #\= previous)) (credential-name-p previous)
                            (not (uiop:string-prefix-p "-" arg)))
                       "[redacted]")
                      (t (redact-text arg)))))

(defun redact-object (value &optional key)
  "VALUE, decoded inspect JSON found under KEY, with every credential taken
out: Env entries by REDACT-ENV-ENTRY, command lines by REDACT-ARGS, the
values of credential-named labels and options, and REDACT-TEXT over every
other string. VALUE itself is left as it was; a copy is answered."
  (cond ((hash-table-p value)
         (let ((copy (nlk:json-object))
               (named (member key '("Labels" "Options" "DriverOpts" "Annotations") :test #'equal)))
           (maphash (lambda (k v)
                      (setf (gethash k copy)
                            (if (and named (stringp v) (credential-name-p k))
                                "[redacted]"
                                (redact-object v k))))
                    value)
           copy))
        ((and (vectorp value) (not (stringp value)))
         (cond ((equal key "Env") (map 'vector #'redact-env-entry value))
               ((member key '("Cmd" "Entrypoint" "Args" "Test" "Shell") :test #'equal)
                (coerce (redact-args (coerce value 'list)) 'vector))
               (t (map 'vector (lambda (v) (redact-object v)) value))))
        ((stringp value) (redact-text value))
        (t value)))

(defun env-secrets (env)
  "The values ENV (Env entries, NAME=VALUE) carries that a container's logs
must never show: the value of every credential-named variable, and every
URL password inside any value."
  (loop for entry in (coerce (or env '()) 'list)
        for equals = (and (stringp entry) (position #\= entry))
        for name = (and equals (subseq entry 0 equals))
        for value = (and equals (subseq entry (1+ equals)))
        when (and value (credential-name-p name) (>= (length value) 4))
          collect value
        when value
          append (url-passwords value)))

(defun url-passwords (value)
  "The password of every scheme://user:password@ in VALUE, four characters
or more, so a variable holding several URLs gives up each."
  (loop with start = 0
        for mark = (search "://" value :start2 start)
        while mark
        append (let* ((from (+ 3 mark))
                      (end (or (position-if (lambda (c) (or (find c "/?#,; ") (member c '(#\Tab #\Newline)))) value :start from)
                               (length value)))
                      (at (position #\@ value :start from :end end :from-end t))
                      (colon (and at (position #\: value :start from :end at))))
                 (setf start from)
                 (and colon (>= (- at colon 1) 4) (list (subseq value (1+ colon) at))))))
