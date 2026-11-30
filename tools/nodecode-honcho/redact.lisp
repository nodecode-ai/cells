;;;; redact.lisp --- Secret redaction, loop/noise guards, representation filtering, and prompt formatting.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode-honcho)

;;; --- secret redaction scanners -----------------------------------------------

(defparameter +max-honcho-message-chars+ 25000
  "Hard Honcho v3 MAX_MESSAGE_SIZE ceiling enforced on every outbound message.")

(defun make-redact-rule (pattern replacement &key case-insensitive)
  "Build one (SCANNER . REPLACEMENT) rule for REDACT-SECRETS."
  (cons (cl-ppcre:create-scanner pattern :case-insensitive-mode case-insensitive)
        replacement))

(defparameter *secret-rules*
  (list
   ;; PEM private key blocks (multiline)
   (make-redact-rule
    "-----BEGIN [A-Z ]*PRIVATE KEY-----[\\s\\S]*?-----END [A-Z ]*PRIVATE KEY-----"
    "[REDACTED PRIVATE KEY]")
   ;; Authorization headers (Bearer / Basic / Token)
   (make-redact-rule
    "(authorization:\\s*(?:bearer|basic|token)\\s+)[^\\s\"']+"
    '(0 "***")
    :case-insensitive t)
   ;; Cookie / Set-Cookie headers
   (make-redact-rule
    "((?:^|[\\r\\n])\\s*(?:set-)?cookie\\s*:\\s*)[^\\r\\n]+"
    '(0 "***")
    :case-insensitive t)
   ;; URL embedded credentials: scheme://user:pass@host
   (make-redact-rule
    "([a-z][a-z0-9+.-]*://[^/\\s:@]+:)[^@\\s]+@"
    '(0 "***@")
    :case-insensitive t)
   ;; Azure connection string / SAS keys
   (make-redact-rule
    "((?:AccountKey|SharedAccessKey|SharedAccessSignature)\\s*=\\s*)[^;\\s\"']+"
    '(0 "***")
    :case-insensitive t)
   ;; Env / assignment pairs: KEY=value
   (make-redact-rule
    "\\b(\\w*(?:PASSWORD|PASSWD|PWD|SECRET|TOKEN|API_?KEY|ACCESS_KEY|CREDENTIALS?)\\w*)\\s*=\\s*(?:\"[^\"]*\"|'[^']*'|[^\\s;|&\"']+)"
    '(0 "=***")
    :case-insensitive t)
   ;; CLI secret flags: --token val / --api-key=val
   (make-redact-rule
    "(--(?:password|passwd|pwd|token|api-?key|secret|auth)[= ])(?:\"[^\"]*\"|'[^']*'|[^\\s;|&\"']+)"
    '(0 "***")
    :case-insensitive t)
   ;; JSON secret string fields (bounded affixes to prevent ReDoS; excludes tokens & pwd)
   (make-redact-rule
    "(\"[\\w-]{0,64}(?:password|passwd|secret|api[-_]?key|access[-_]?key|private[-_]?key|client[-_]?secret|refresh[-_]?token|access[-_]?token|auth[-_]?token|bearer[-_]?token|credentials?|token(?![sS]))[\\w-]{0,64}\"\\s*:\\s*)\"[^\"]*\""
    '(0 "\"***\"")
    :case-insensitive t)
   ;; YAML / header secret lines (bounded affixes; excludes tokens & pwd)
   (make-redact-rule
    "((?:^|[\\r\\n])\\s*[\\w-]{0,64}(?:password|passwd|secret|api[-_]?key|access[-_]?key|private[-_]?key|client[-_]?secret|refresh[-_]?token|access[-_]?token|auth[-_]?token|bearer[-_]?token|credentials?|x-api-key|token(?![sS]))\\s*:\\s*)(?:\"[^\"]*\"|'[^']*'|[^\\s#\"']+)"
    '(0 "***")
    :case-insensitive t)
   ;; Known provider token prefixes and webhooks
   (make-redact-rule "hch[_-]?[A-Za-z0-9_-]{16,}" "***")
   (make-redact-rule "AKIA[0-9A-Z]{16}" "***")
   (make-redact-rule "(?:sk|rk)_(?:live|test)_[A-Za-z0-9]{16,}" "***")
   (make-redact-rule "sk-[A-Za-z0-9_-]{16,}" "***")
   (make-redact-rule "(?:ghp|gho|ghu|ghs|ghr)_[A-Za-z0-9]{20,}" "***")
   (make-redact-rule "github_pat_[A-Za-z0-9_]{20,}" "***")
   (make-redact-rule "xox[baprs]-[A-Za-z0-9-]{10,}" "***")
   (make-redact-rule "glpat-[A-Za-z0-9_-]{20,}" "***")
   (make-redact-rule "npm_[A-Za-z0-9]{36}" "***")
   (make-redact-rule "AIza[0-9A-Za-z_-]{35}" "***")
   (make-redact-rule "\\b\\d{8,10}:[A-Za-z0-9_-]{30,}" "***")
   (make-redact-rule "https://hooks\\.slack\\.com/services/[A-Za-z0-9/_-]+" "***")
   ;; JWTs
   (make-redact-rule "\\beyJ[A-Za-z0-9_-]{8,}\\.[A-Za-z0-9_-]{8,}\\.[A-Za-z0-9_-]{4,}" "***"))
  "Pre-compiled secret redaction rules applied to every captured turn before upload.")

(defun redact-secrets (text &optional extra-patterns)
  "Redact credentials, tokens, headers, private keys, and EXTRA-PATTERNS in TEXT.
Invalid regexes in EXTRA-PATTERNS are skipped safely."
  (if (not (stringp text))
      text
      (let ((out text))
        (dolist (rule *secret-rules*)
          (setf out (cl-ppcre:regex-replace-all (car rule) out (cdr rule))))
        (dolist (pat extra-patterns)
          (when (non-empty pat)
            (let ((scanner (ignore-errors
                             (cl-ppcre:create-scanner pat :case-insensitive-mode t))))
              (when scanner
                (setf out (cl-ppcre:regex-replace-all scanner out "***"))))))
        out)))

;;; --- injected-block stripping, noise detection & truncation ------------------

(defparameter *honcho-block-scanner*
  (cl-ppcre:create-scanner "<honcho-memory\\b[^>]*>[\\s\\S]*?</honcho-memory>"
                           :case-insensitive-mode t))

(defparameter *system-reminder-scanner*
  (cl-ppcre:create-scanner "<system-reminder\\b[^>]*>[\\s\\S]*?</system-reminder>"
                           :case-insensitive-mode t))

(defparameter *blank-run-scanner*
  (cl-ppcre:create-scanner "\\n{3,}"))

(defparameter *noise-prefixes*
  '("<honcho-memory"
    "<system-reminder"
    "<harness"
    "[SYSTEM NOTIFICATION"
    "<task-notification"
    "[experience]")
  "Prefixes marking internal harness/notification messages that must not be captured.")

(defun strip-injected-blocks (text)
  "Remove <honcho-memory ...>...</honcho-memory> and <system-reminder>...</system-reminder> blocks."
  (if (not (stringp text))
      ""
      (let* ((no-honcho (cl-ppcre:regex-replace-all *honcho-block-scanner* text ""))
             (no-rem (cl-ppcre:regex-replace-all *system-reminder-scanner* no-honcho ""))
             (norm (cl-ppcre:regex-replace-all "\\r\\n" no-rem (string #\Newline)))
             (compact (cl-ppcre:regex-replace-all *blank-run-scanner* norm
                                                  (format nil "~%~%"))))
        (nlk:trimmed compact))))

(defun prefix-ci-p (prefix text)
  "True when TEXT begins with PREFIX (case-insensitive)."
  (and (>= (length text) (length prefix))
       (string-equal prefix text :end2 (length prefix))))

(defun internal-noise-p (text)
  "True when TEXT (after stripping injected blocks and trimming) is empty or internal harness noise."
  (if (not (stringp text))
      t
      (let ((cleaned (strip-injected-blocks text)))
        (or (zerop (length cleaned))
            (not (null (some (lambda (prefix) (prefix-ci-p prefix cleaned))
                             *noise-prefixes*)))))))

(defun truncate-message (text max-chars)
  "Clip TEXT to at most (min MAX-CHARS 25000) characters."
  (if (not (stringp text))
      ""
      (let ((limit (max 0 (min (if (and (integerp max-chars) (plusp max-chars))
                                   max-chars
                                   +max-honcho-message-chars+)
                               +max-honcho-message-chars+))))
        (if (<= (length text) limit)
            text
            (subseq text 0 limit)))))

;;; --- peer representation filtering -------------------------------------------

(defparameter *low-medium-pattern-scanner*
  (cl-ppcre:create-scanner "^\\s*\\*\\*Pattern\\*\\*\\s*\\[(?:medium|low)\\]:"
                           :case-insensitive-mode t))

(defparameter *observation-header-scanner*
  (cl-ppcre:create-scanner "^\\s*\\*\\*(?:Pattern|Observation)\\*\\*"
                           :case-insensitive-mode t))

(defparameter *meta-line-scanner*
  (cl-ppcre:create-scanner "^\\s*(?:Type|Sources|Premises):"
                           :case-insensitive-mode t))

(defparameter *meta-child-scanner*
  (cl-ppcre:create-scanner "^\\s*(?:- |\\.\\.\\.\\s*and\\b)"
                           :case-insensitive-mode t))

(defun split-lines (text)
  "Split TEXT on LF into a list of lines (normalizing CRLF)."
  (let* ((norm (cl-ppcre:regex-replace-all "\\r\\n" text (string #\Newline)))
         (lines '())
         (start 0)
         (len (length norm)))
    (loop for nl = (position #\Newline norm :start start)
          while nl
          do (push (subseq norm start nl) lines)
             (setf start (1+ nl))
          finally (push (subseq norm start len) lines))
    (nreverse lines)))

(defun join-lines (lines &optional (sep (string #\Newline)))
  "Join a list of strings LINES with SEP."
  (with-output-to-string (out)
    (loop for item in lines
          for first = t then nil
          do (unless first (write-string sep out))
             (write-string item out))))

(defun split-observation-blocks (lines)
  "Group cleaned representation LINES into observation blocks (by blank lines or **Header** starts)."
  (let ((blocks '())
        (current '()))
    (flet ((flush ()
             (when current
               (let ((text (nlk:trimmed (join-lines (nreverse current)))))
                 (when (plusp (length text))
                   (push text blocks)))
               (setf current '()))))
      (dolist (line lines)
        (let ((trimmed (nlk:trimmed line)))
          (cond ((zerop (length trimmed))
                 (flush))
                ((and current (cl-ppcre:scan *observation-header-scanner* line))
                 (flush)
                 (push line current))
                (t
                 (push line current)))))
      (flush))
    (nreverse blocks)))

(defun filter-representation (text &key (max-conclusions 4))
  "Filter a Honcho peer representation: drop [medium]/[low] Pattern blocks (keep [high]),
strip Type:/Sources:/Premises: lines and child bullets, and keep at most the last MAX-CONCLUSIONS blocks."
  (if (not (non-empty text))
      ""
      (let ((kept-lines '())
            (skip-pattern nil)
            (skip-meta nil))
        (dolist (line (split-lines text))
          (let ((blank-p (zerop (length (nlk:trimmed line)))))
            (when (and skip-pattern
                       (or blank-p
                           (cl-ppcre:scan *observation-header-scanner* line)))
              (setf skip-pattern nil))
            (cond (skip-pattern nil)
                  ((cl-ppcre:scan *low-medium-pattern-scanner* line)
                   (setf skip-pattern t
                         skip-meta nil))
                  ((cl-ppcre:scan *meta-line-scanner* line)
                   (setf skip-meta t))
                  ((and skip-meta (cl-ppcre:scan *meta-child-scanner* line))
                   nil)
                  (t
                   (setf skip-meta nil)
                   (push line kept-lines)))))
        (let* ((blocks (split-observation-blocks (nreverse kept-lines)))
               (selected
                 (cond ((and (integerp max-conclusions) (zerop max-conclusions))
                        '())
                       ((and (integerp max-conclusions)
                             (plusp max-conclusions)
                             (> (length blocks) max-conclusions))
                        (subseq blocks (- (length blocks) max-conclusions)))
                       (t blocks))))
          (join-lines selected (format nil "~%~%"))))))

;;; --- memory block formatting & fence defanging -------------------------------

(defparameter *fence-escape-scanner*
  (cl-ppcre:create-scanner "<(\\s*/?\\s*honcho-memory)"
                           :case-insensitive-mode t))

(defun escape-memory-fence (text)
  "Defang literal <honcho-memory> or </honcho-memory> tags inside memory payloads."
  (if (not (stringp text))
      ""
      (cl-ppcre:regex-replace-all *fence-escape-scanner* text '("&lt;" 0))))

(defun normalize-peer-card (peer-card)
  "Normalize PEER-CARD (string, list, or vector of strings) into a single trimmed string or NIL."
  (cond ((stringp peer-card) (non-empty peer-card))
        ((or (listp peer-card) (vectorp peer-card))
         (let ((items (loop for entry in (coerce peer-card 'list)
                            for text = (non-empty entry)
                            when text
                              collect text)))
           (when items
             (join-lines items))))
        (t nil)))

(defun select-budgeted-sections (sections budget)
  "Select whole SECTIONS in priority order that fit within BUDGET characters."
  (let ((kept '())
        (used 0))
    (dolist (section sections)
      (let* ((sep-len (if kept 2 0))
             (need (+ used sep-len (length section))))
        (when (<= need budget)
          (push section kept)
          (setf used need))))
    (nreverse kept)))

(defun sanitize-peer-attr (peer)
  "Sanitize PEER for safe use inside an XML attribute value."
  (let* ((raw (or (non-empty peer) "user"))
         (clean (cl-ppcre:regex-replace-all "[\"<>&\\r\\n]" raw "")))
    (if (plusp (length clean)) clean "user")))

(defun format-memory-block (&key peer peer-card summary dialectic representation directives (max-chars 6000))
  "Assemble a priority-budgeted whole-section <honcho-memory> block, or NIL if no memory has content."
  (let* ((peer-label (sanitize-peer-attr peer))
         (card-text (normalize-peer-card peer-card))
         (summary-text (non-empty summary))
         (dialectic-text (non-empty dialectic))
         (repr-text (non-empty representation))
         (candidates
           (remove nil
                   (list (when card-text
                           (format nil "[Profile: ~a]~%~a"
                                   peer-label (escape-memory-fence card-text)))
                         (when summary-text
                           (format nil "[Session so far]~%~a"
                                   (escape-memory-fence summary-text)))
                         (when dialectic-text
                           (format nil "[What Honcho concludes about ~a]~%~a"
                                   peer-label (escape-memory-fence dialectic-text)))
                         (when repr-text
                           (format nil "[What Honcho knows about ~a]~%~a"
                                   peer-label (escape-memory-fence repr-text)))))))
    (when candidates
      (let* ((budget (if (and (integerp max-chars) (plusp max-chars)) max-chars 6000))
             (open-tag (format nil "<honcho-memory peer=\"~a\">" peer-label))
             (close-tag "</honcho-memory>")
             (overhead (+ (length open-tag) 1 1 (length close-tag)))
             (inner-budget (- budget overhead))
             (dir-text (let ((raw (non-empty directives)))
                         (and raw (escape-memory-fence raw)))))
        (when (plusp inner-budget)
          (let* ((with-dir-budget (if dir-text
                                      (- inner-budget (+ (length dir-text) 2))
                                      inner-budget))
                 (kept (if (and dir-text (plusp with-dir-budget))
                           (select-budgeted-sections candidates with-dir-budget)
                           '()))
                 (include-dir (and dir-text (not (null kept)))))
            (unless kept
              (setf kept (select-budgeted-sections candidates inner-budget)
                    include-dir nil))
            (when kept
              (let ((body (join-lines (if include-dir
                                          (cons dir-text kept)
                                          kept)
                                      (format nil "~%~%"))))
                (format nil "~a~%~a~%~a" open-tag body close-tag)))))))))

;;; --- channel / room speaker extraction ---------------------------------------

(defparameter *room-speaker-scanner*
  (cl-ppcre:create-scanner
   "^([^\\s\\[:(][^\\r\\n\\[:(]*?)\\s*(?:\\([^\\r\\n)]+\\)\\s*)?\\[(?:[^\\r\\n\\]]*\\s)?[mur](?:\\d+|\\.\\.\\.)[^\\r\\n\\]]*\\]:\\s*([\\s\\S]*)$"))

(defun extract-room-speaker (text)
  "Parse a Nodecode channel speaker line ('speaker (operator) [m...]: body' or
'speaker [m... u...]: body') => (values SPEAKER-NAME BODY), or (values NIL TEXT)."
  (if (not (stringp text))
      (values nil text)
      (let ((trimmed (nlk:trimmed text)))
        (cl-ppcre:register-groups-bind (speaker body)
            (*room-speaker-scanner* trimmed)
          (let ((name (non-empty speaker)))
            (when name
              (return-from extract-room-speaker (values name (or body ""))))))
        (values nil text))))
