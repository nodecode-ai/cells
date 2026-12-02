;;;; tools.lisp --- ffuf_fuzz, the flags it carries, and the results it reads.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; ffuf replaces the keyword FUZZ in a URL, body or header with each word of
;;;; a wordlist and reports the responses its matchers keep. The target host
;;;; must be inside the section's scope, a call's rate, threads and running
;;;; time are capped by the section's ceilings, and a header's value never
;;;; reaches the answer. ffuf -json writes one object per kept response; the
;;;; word it tried rides base64-encoded in input.FUZZ, which this file decodes.

(in-package #:nodecode-ffuf)

(defun base64-decode (text)
  "TEXT, standard base64, decoded and read as UTF-8; NIL when it is not
base64."
  (let ((alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")
        (bits 0) (count 0)
        (bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for c across (string-right-trim "=" text)
          for value = (position c alphabet)
          do (unless value (return-from base64-decode nil))
             (setf bits (logior (ash bits 6) value))
             (incf count 6)
             (when (>= count 8)
               (decf count 8)
               (vector-push-extend (ldb (byte 8 count) bits) bytes)
               (setf bits (ldb (byte count 0) bits))))
    (handler-case (sb-ext:octets-to-string (coerce bytes '(vector (unsigned-byte 8))) :external-format :utf-8)
      (error () nil))))

(defun ranges (text what)
  "TEXT as ffuf takes a status, size, word or line filter: numbers and
ranges, comma separated (200,301 or 100-200), or all."
  (unless (blank-p text)
    (let ((value (string-downcase (remove #\Space (nlk:trimmed text)))))
      (unless (or (string= value "all")
                  (and (every (lambda (c) (or (digit-char-p c) (member c '(#\, #\-)))) value)
                       (digit-char-p (char value 0))))
        (fail "~a takes numbers and ranges like 200,301 or 100-200, got ~s" what text))
      value)))

(defun headers (items)
  "ITEMS as \"Name: value\" strings, refused when one has no colon or holds
a line break."
  (let ((items (strings items "headers")))
    (dolist (item items items)
      (unless (and (position #\: item) (plusp (position #\: item)))
        (fail "a header is \"Name: value\", got ~s" item))
      (when (find-if (lambda (c) (member c '(#\Return #\Newline))) item)
        (fail "a header may not hold a line break")))))

(defun header-secrets (items)
  "The values of the headers ITEMS that may carry a credential, which every
answer redacts wherever they appear: all but those PUBLIC-HEADER-P passes, so
a Host value is not stripped out of every URL in the answer."
  (loop for item in items
        for colon = (position #\: item)
        unless (public-header-p (subseq item 0 colon) (subseq item (1+ colon)))
          collect (nlk:trimmed (subseq item (1+ colon)))))

(defun fuzz-url-checked (text)
  "TEXT as the url ffuf gets: http:// or https://, with FUZZ nowhere in its
host or port, so the host the scope checks is the host every request
reaches. A virtual-host run keeps the url on a scoped host and puts FUZZ in a
Host header instead."
  (let* ((url (value text "url"))
         (end (scheme-end url)))
    (unless (and end (member (string-downcase (subseq url 0 (- end 3))) '("http" "https") :test #'string=))
      (fail "url must be a full http:// or https:// URL, like https://app.example.com/FUZZ"))
    (let ((authority (subseq url end (or (position-if (lambda (c) (find c "/?#")) url :start end) (length url)))))
      (when (search "FUZZ" authority)
        (fail "FUZZ may not stand in the url's host or port (~a): every request must reach the scoped host. To find virtual hosts keep the url on a scoped host and send the header \"Host: FUZZ.example.com\""
              authority)))
    url))

(nlk:define-contract fuzz
  (:doc "Fuzz one web target with ffuf inside the operator's scope (the ffuf section's scope): find hidden paths, files, parameters or virtual hosts by putting each word of a wordlist where FUZZ stands in the URL, the body or a header, and keeping the responses the matchers select.")
  ("url" :text :required t
   :doc "the target URL with FUZZ where each word goes in its path or query, e.g. https://app.example.com/FUZZ or https://app.example.com/api?FUZZ=1; never in its host (use a Host: FUZZ.example.com header for virtual hosts)")
  ("wordlist" :string :doc "the absolute path of a wordlist file, one word per line")
  ("words" :array :of :string :doc "a short list of words to try instead of a wordlist file, at most the section's max_inline_words")
  ("extensions" :array :of :string :doc "extensions each word is also tried with, e.g. .php, .bak")
  ("method" :string :slot http-method :options '("GET" "POST" "PUT" "PATCH" "DELETE" "HEAD" "OPTIONS") :doc "the HTTP method; GET unless named")
  ("data" :string :doc "a request body, FUZZ allowed in it")
  ("headers" :array :of :string :doc "headers to send, each \"Name: value\", FUZZ allowed (Host: FUZZ.example.com finds virtual hosts); values other than Host, Accept, Content-Type, User-Agent, Origin and Referer are redacted from the answer")
  ("match_codes" :string :doc "keep these status codes (ffuf's default: 200-299,301,302,307,401,403,405,500), or all")
  ("match_size" :string :doc "keep responses of these sizes in bytes")
  ("match_words" :string :doc "keep responses with these word counts")
  ("match_lines" :string :doc "keep responses with these line counts")
  ("match_regex" :string :doc "keep responses whose body matches this regular expression")
  ("filter_codes" :string :doc "drop these status codes, e.g. 404,403")
  ("filter_size" :string :doc "drop responses of these sizes, e.g. the size of the site's not-found page")
  ("filter_words" :string :doc "drop responses with these word counts")
  ("filter_lines" :string :doc "drop responses with these line counts")
  ("filter_regex" :string :doc "drop responses whose body matches this regular expression")
  ("auto_calibrate" :boolean :doc "let ffuf learn the not-found response and filter it (-ac)")
  ("recursion_depth" :integer :doc "recurse into found directories this many levels (the URL must end in FUZZ)")
  ("rate" :integer :doc "requests per second, at most the section's rate")
  ("threads" :integer :doc "concurrent requests, at most the section's threads")
  ("timeout" :integer :doc "seconds one request may take (ffuf's default is 10)")
  ("max_time" :integer :doc "seconds the whole run may take, at most the section's max_time"))

(defun results-report (out)
  "The answer ffuf's JSON lines make: how many responses were kept, then one
line each: status, size, words, lines, the word, the URL and a redirect."
  (let* ((results (remove-if-not (lambda (object) (field object "status")) (json-lines out)))
         (limit (setting :max-results)))
    (with-output-to-string (stream)
      (format stream "~d result~:p (status size words lines word url)~%" (length results))
      (loop for result in results
            for listed from 0
            while (< listed limit)
            do (format stream "  ~a ~aB ~aw ~al ~s ~a~@[ -> ~a~]~%"
                       (or (text result "status") "?") (or (text result "length") "?")
                       (or (text result "words") "?") (or (text result "lines") "?")
                       (let ((encoded (text result "input" "FUZZ")))
                         (or (and encoded (base64-decode encoded)) encoded "?"))
                       (or (text result "url") "?")
                       (text result "redirectlocation")))
      (when (> (length results) limit)
        (format stream "... ~d more result~:p not listed (the ffuf section's max_results, ~d): add a filter, or raise it~%"
                (- (length results) limit) limit)))))

(defun inline-wordlist (words)
  "WORDS written one per line to a fresh temporary file => its path."
  (let ((path (uiop:native-namestring
               (merge-pathnames (format nil "nodecode-ffuf-~36r.txt" (random (expt 36 10)))
                                (uiop:temporary-directory)))))
    (with-open-file (stream path :direction :output :if-exists :error)
      (format stream "~{~a~%~}" words))
    path))

(defun fuzz (call)
  "ffuf_fuzz: one ffuf run, its target inside the scope."
  (let* ((url (fuzz-url-checked (fuzz-url call)))
         (wordlist (fuzz-wordlist call))
         (words (remove-if #'blank-p (coerce (or (fuzz-words call) '()) 'list)))
         (headers (headers (fuzz-headers call)))
         (data (fuzz-data call)))
    (in-scope url :what "url")
    (unless (or (search "FUZZ" url) (and data (search "FUZZ" data)) (some (lambda (h) (search "FUZZ" h)) headers))
      (fail "put FUZZ where the words go: in the url, the data or a header"))
    (when (eq (blank-p wordlist) (null words))
      (fail "ffuf_fuzz takes exactly one of wordlist (an absolute file path) or words (a short list)"))
    (when (> (length words) (setting :max-inline-words))
      (fail "words holds ~d; at most ~d inline, give a wordlist file for more" (length words) (setting :max-inline-words)))
    (when (some (lambda (word) (find-if (lambda (c) (member c '(#\Return #\Newline))) word)) words)
      (fail "a word may not hold a line break"))
    (let* ((max-time (ceiling-of (fuzz-max-time call) (setting :max-time) "max_time"))
           (file (if words (inline-wordlist words) (absolute wordlist :what "wordlist"))))
      (unwind-protect
           (run-tool (append (setting :command)
                             (list (format nil "-u=~a" url) (format nil "-w=~a" file)
                                   "-json" "-s" "-noninteractive")
                             (joined "-e" (strings (fuzz-extensions call) "extensions"))
                             (option "-X" (fuzz-http-method call))
                             (option "-d" data "data")
                             (mapcar (lambda (header) (format nil "-H=~a" header)) headers)
                             (option "-mc" (ranges (fuzz-match-codes call) "match_codes"))
                             (option "-ms" (ranges (fuzz-match-size call) "match_size"))
                             (option "-mw" (ranges (fuzz-match-words call) "match_words"))
                             (option "-ml" (ranges (fuzz-match-lines call) "match_lines"))
                             (option "-mr" (fuzz-match-regex call) "match_regex")
                             (option "-fc" (ranges (fuzz-filter-codes call) "filter_codes"))
                             (option "-fs" (ranges (fuzz-filter-size call) "filter_size"))
                             (option "-fw" (ranges (fuzz-filter-words call) "filter_words"))
                             (option "-fl" (ranges (fuzz-filter-lines call) "filter_lines"))
                             (option "-fr" (fuzz-filter-regex call) "filter_regex")
                             (switch "-ac" (fuzz-auto-calibrate call))
                             (let ((depth (fuzz-recursion-depth call)))
                               (when depth
                                 (unless (and (integerp depth) (<= 1 depth 5))
                                   (fail "recursion_depth takes 1 to 5, got ~s" depth))
                                 (unless (uiop:string-suffix-p url "FUZZ")
                                   (fail "recursion needs a url that ends in FUZZ"))
                                 (list "-recursion" (format nil "-recursion-depth=~d" depth))))
                             (number-option "-rate" (ceiling-of (fuzz-rate call) (setting :rate) "rate"))
                             (number-option "-t" (ceiling-of (fuzz-threads call) (setting :threads) "threads"))
                             (let ((timeout (fuzz-timeout call)))
                               (when timeout
                                 (unless (and (integerp timeout) (<= 1 timeout 120))
                                   (fail "timeout takes 1 to 120 seconds, got ~s" timeout))
                                 (number-option "-timeout" timeout)))
                             (number-option "-maxtime" max-time))
                     :report #'results-report
                     :secrets (header-secrets headers))
        (when words (ignore-errors (delete-file file)))))))
