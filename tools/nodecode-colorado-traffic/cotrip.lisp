;;;; cotrip.lisp --- one COtrip layer fetched, one corridor filtered, one text.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The original's cotrip_corridor.py, as Lisp: the same base host, the
;;;; same six layer names, the same corridor box, the same reading of CDOT's
;;;; fields, and the same rule for what is happening now -- the schedule,
;;;; never the `active' flag, which CDOT sets true for future night work.
;;;; Everything here is pure but FETCH-FEATURES, the one seam a test stubs:
;;;; the test run has no network.
;;;;
;;;; The plugin's script was the whole program; here it is the data half, and
;;;; cell.lisp is the tool, the command and the section.

(in-package #:nodecode-colorado-traffic)

;;; --- what COtrip answers ------------------------------------------------------

(defparameter +base+ "https://api-511x-co.carsprogram.org"
  "CDOT's public 511 API: no key, no account, no telemetry.")

(defparameter +layers+
  '(("incidents" . "roadReports")
    ("closures" . "roadClosures")
    ("work" . "roadWork")
    ("waze" . "wazeReports")
    ("winter" . "winterDriving")
    ("chains" . "chainLaws"))
  "The layer names a user types, and the classification CDOT knows it by.")

(defparameter +default-layers+ '("incidents" "closures" "work" "waze")
  "What is asked for when the section and the caller name none.")

(defparameter +corridors+
  '(("i70-golden-denver"
     :route "I-70" :min 259.0 :max 279.0
     :label "I-70 Golden to east Denver (MP 259-279, C-470 through Quebec)")
    ("i70-golden-i25"
     :route "I-70" :min 259.0 :max 274.5
     :label "I-70 Golden to I-25 (MP 259-274.5)"))
  "The corridors the plugin ships, unchanged: a route and a mile-point box.")

;; routePositiveBearing is a direction of the route, not of the compass: on
;; I-70 positive is east, on I-25 it is north. DIRECTION maps both.
(defparameter +bearings+
  '(("E" "eastbound" "westbound")
    ("W" "westbound" "eastbound")
    ("N" "northbound" "southbound")
    ("S" "southbound" "northbound"))
  "Bearing letter => (positive direction, negative direction).")

(defparameter +layer-titles+
  '(("incidents" . "Incidents") ("closures" . "Closures") ("work" . "Scheduled work")
    ("waze" . "Waze via COtrip") ("winter" . "Winter driving") ("chains" . "Chain laws"))
  "How a layer is headed in the answer.")

(defparameter +entities+
  (let ((table (make-hash-table :test 'equal)))
    (loop for (name code) on
          '("apos" 39 "quot" 34 "amp" 38 "lt" 60 "gt" 62 "nbsp" 160 "iexcl" 161 "cent" 162
            "pound" 163 "curren" 164 "yen" 165 "brvbar" 166 "sect" 167 "uml" 168 "copy" 169
            "ordf" 170 "laquo" 171 "not" 172 "shy" 173 "reg" 174 "macr" 175 "deg" 176
            "plusmn" 177 "sup2" 178 "sup3" 179 "acute" 180 "micro" 181 "para" 182
            "middot" 183 "cedil" 184 "sup1" 185 "ordm" 186 "raquo" 187 "frac14" 188
            "frac12" 189 "frac34" 190 "iquest" 191 "Agrave" 192 "Aacute" 193 "Acirc" 194
            "Atilde" 195 "Auml" 196 "Aring" 197 "AElig" 198 "Ccedil" 199 "Egrave" 200
            "Eacute" 201 "Ecirc" 202 "Euml" 203 "Igrave" 204 "Iacute" 205 "Icirc" 206
            "Iuml" 207 "ETH" 208 "Ntilde" 209 "Ograve" 210 "Oacute" 211 "Ocirc" 212
            "Otilde" 213 "Ouml" 214 "times" 215 "Oslash" 216 "Ugrave" 217 "Uacute" 218
            "Ucirc" 219 "Uuml" 220 "Yacute" 221 "THORN" 222 "szlig" 223 "agrave" 224
            "aacute" 225 "acirc" 226 "atilde" 227 "auml" 228 "aring" 229 "aelig" 230
            "ccedil" 231 "egrave" 232 "eacute" 233 "ecirc" 234 "euml" 235 "igrave" 236
            "iacute" 237 "icirc" 238 "iuml" 239 "eth" 240 "ntilde" 241 "ograve" 242
            "oacute" 243 "ocirc" 244 "otilde" 245 "ouml" 246 "divide" 247 "oslash" 248
            "ugrave" 249 "uacute" 250 "ucirc" 251 "uuml" 252 "yacute" 253 "thorn" 254
            "yuml" 255 "OElig" 338 "oelig" 339 "Scaron" 352 "scaron" 353 "Yuml" 376
            "fnof" 402 "circ" 710 "tilde" 732 "Alpha" 913 "Beta" 914 "Gamma" 915 "Delta" 916
            "Epsilon" 917 "Zeta" 918 "Eta" 919 "Theta" 920 "Iota" 921 "Kappa" 922
            "Lambda" 923 "Mu" 924 "Nu" 925 "Xi" 926 "Omicron" 927 "Pi" 928 "Rho" 929
            "Sigma" 931 "Tau" 932 "Upsilon" 933 "Phi" 934 "Chi" 935 "Psi" 936 "Omega" 937
            "alpha" 945 "beta" 946 "gamma" 947 "delta" 948 "epsilon" 949 "zeta" 950
            "eta" 951 "theta" 952 "iota" 953 "kappa" 954 "lambda" 955 "mu" 956 "nu" 957
            "xi" 958 "omicron" 959 "pi" 960 "rho" 961 "sigmaf" 962 "sigma" 963 "tau" 964
            "upsilon" 965 "phi" 966 "chi" 967 "psi" 968 "omega" 969 "thetasym" 977
            "upsih" 978 "piv" 982 "ensp" 8194 "emsp" 8195 "thinsp" 8201 "zwnj" 8204
            "zwj" 8205 "lrm" 8206 "rlm" 8207 "ndash" 8211 "mdash" 8212 "lsquo" 8216
            "rsquo" 8217 "sbquo" 8218 "ldquo" 8220 "rdquo" 8221 "bdquo" 8222 "dagger" 8224
            "Dagger" 8225 "bull" 8226 "hellip" 8230 "permil" 8240 "prime" 8242 "Prime" 8243
            "lsaquo" 8249 "rsaquo" 8250 "oline" 8254 "frasl" 8260 "euro" 8364 "image" 8465
            "weierp" 8472 "real" 8476 "trade" 8482 "alefsym" 8501 "larr" 8592 "uarr" 8593
            "rarr" 8594 "darr" 8595 "harr" 8596 "crarr" 8629 "lArr" 8656 "uArr" 8657
            "rArr" 8658 "dArr" 8659 "hArr" 8660 "forall" 8704 "part" 8706 "exist" 8707
            "empty" 8709 "nabla" 8711 "isin" 8712 "notin" 8713 "ni" 8715 "prod" 8719
            "sum" 8721 "minus" 8722 "lowast" 8727 "radic" 8730 "prop" 8733 "infin" 8734
            "ang" 8736 "and" 8743 "or" 8744 "cap" 8745 "cup" 8746 "int" 8747 "there4" 8756
            "sim" 8764 "cong" 8773 "asymp" 8776 "ne" 8800 "equiv" 8801 "le" 8804 "ge" 8805
            "sub" 8834 "sup" 8835 "nsub" 8836 "sube" 8838 "supe" 8839 "oplus" 8853
            "otimes" 8855 "perp" 8869 "sdot" 8901 "lceil" 8968 "rceil" 8969 "lfloor" 8970
            "rfloor" 8971 "lang" 9001 "rang" 9002 "loz" 9674 "spades" 9824 "clubs" 9827
            "hearts" 9829 "diams" 9830)
          by #'cddr
          do (setf (gethash name table) code))
    table)
  "Named character reference => its code point: HTML 4's 252 and XML's apos, the
names COtrip's prose writes (&bull; heads every line of a work schedule).")

(defun corridor-spec (name)
  "The corridor NAMEs, or a refusal naming the ones there are."
  (or (cdr (assoc name +corridors+ :test #'string=))
      (fail "~s is no corridor: ~{~a~^, ~}" name (mapcar #'car +corridors+))))

(defun layer-classification (name)
  "The COtrip classification NAME asks for, or a refusal naming the layers."
  (or (cdr (assoc name +layers+ :test #'string=))
      (fail "~s is no COtrip layer: ~{~a~^, ~}" name (mapcar #'car +layers+))))

;;; --- the one fetch -------------------------------------------------------------

(defun fetch-features (classification)
  "The FEATURES vector one COtrip layer answers, or a refusal."
  ;; No key and no account, one GET, one host: the plugin's own disclosure.
  (let* ((timeout (setting :timeout-seconds))
         (url (format nil "~a/events/map-features?eventClassifications=~a" +base+ classification)))
    (multiple-value-bind (body status)
        (nlk:http :get url
                  :headers '(("accept" . "application/json")
                             ("content-language" . "en"))
                  :timeout timeout
                  :connect-timeout (min 10 timeout))
      (unless (and (integerp status) (< status 300))
        (fail "CDOT answered HTTP ~a for ~a" status url))
      (let ((data (handler-case (nlk:decode-json body) (error () nil))))
        (or (nlk:json-value data :array "features")
            ;; A bare /events answers {"healthy":true}, which is not an empty road.
            (fail "COtrip answered no features for ~a: ~a" classification
                  (if (stringp body) (subseq body 0 (min 120 (length body))) body)))))))

;;; --- reading one feature -------------------------------------------------------

(defun feature-props (feature)
  (nlk:json-value feature :object "properties"))

(defun feature-report (feature)
  (nlk:json-value feature :object "properties" "eventReport"))

(defun feature-location (feature)
  (nlk:json-value feature :object "properties" "eventReport" "location"))

(defun milepoints (feature)
  "The mile points FEATURE names, primary first."
  (let ((location (feature-location feature))
        (points '()))
    (dolist (key '("primaryPoint" "secondaryPoint"))
      (let ((reference (nlk:json-value location :number key "linearReference")))
        (when reference (push reference points))))
    (nreverse points)))

(defun direction (feature)
  "The direction FEATURE runs, from linkDirection and routePositiveBearing."
  (let* ((location (feature-location feature))
         (link (nlk:json-value location :string "linkDirection"))
         (bearing (nlk:json-value location :string "routePositiveBearing"))
         (pair (and bearing (cdr (assoc bearing +bearings+ :test #'string=)))))
    (cond ((equal link "BOTH_DIRECTIONS") "both directions")
          ((and pair (equal link "POSITIVE_DIRECTION")) (first pair))
          ((and pair (equal link "NEGATIVE_DIRECTION")) (second pair))
          (t "an unstated direction"))))

(defun schedule-windows (feature)
  "FEATURE's scheduled windows as (START-EPOCH-MILLIS . END-EPOCH-MILLIS)."
  (let ((windows (nlk:json-value (feature-report feature) :array "scheduleOccurrences"))
        (out '()))
    (when windows
      (dotimes (index (length windows))
        (let ((window (aref windows index)))
          (push (cons (nlk:json-value window :number "startTime" "time")
                      (nlk:json-value window :number "endTime" "time"))
                out))))
    (nreverse out)))

(defun timing (feature now-ms)
  "Whether FEATURE is happening \"now\", is \"upcoming\", or has \"ended\"."
  ;; CDOT's `active' flag is true for future night closures: never read it.
  (let ((windows (schedule-windows feature)))
    (if (null windows)
        (let ((begin (nlk:json-value (feature-report feature) :number "beginTime" "time")))
          (if (and begin (> begin now-ms)) "upcoming" "now"))
        (let ((states (mapcar (lambda (window)
                                (cond ((and (car window) (> (car window) now-ms)) "upcoming")
                                      ((and (cdr window) (< (cdr window) now-ms)) "ended")
                                      (t "now")))
                              windows)))
          (cond ((member "now" states :test #'string=) "now")
                ((member "upcoming" states :test #'string=) "upcoming")
                (t "ended"))))))

(defun overlaps-p (points min-mp max-mp)
  "Whether the stretch POINTS covers any of MIN-MP..MAX-MP."
  (and points
       (<= (reduce #'min points) max-mp)
       (>= (reduce #'max points) min-mp)))

(defun id-starts-with-p (prefix string)
  (and (stringp string) (<= (length prefix) (length string))
       (string= prefix string :end2 (length prefix))))

;;; --- US Mountain civil time ----------------------------------------------------

(defun weekday-of (year month day)
  "DAY's weekday, 0 Sunday."
  (mod (1+ (nth-value 6 (decode-universal-time (encode-universal-time 0 0 12 day month year 0) 0))) 7))

(defun first-sunday (year month)
  "The day of MONTH's first Sunday."
  (+ 1 (mod (- 7 (weekday-of year month 1)) 7)))

(defun mountain-offset (unix &aux (universal (+ unix nlk:+unix-epoch+)))
  "The seconds added to UTC to read UNIX, seconds since the Unix epoch, as US
Mountain civil time."
  ;; DST begins 02:00 on March's second Sunday and ends 02:00 on November's
  ;; first: the rule is fixed, so no timezone database is carried.
  (multiple-value-bind (second minute hour day month year)
      (decode-universal-time universal 0)
    (declare (ignore second minute hour day month))
    (let* ((starts (+ (encode-universal-time 0 0 2 (+ (first-sunday year 3) 7) 3 year 0)
                      (* 7 3600)))
           (ends (+ (encode-universal-time 0 0 2 (first-sunday year 11) 11 year 0)
                    (* 6 3600))))
      (if (and (>= universal starts) (< universal ends)) -21600 -25200))))

(defun stamp (millis)
  "MILLIS since the Unix epoch, as COtrip's feed carries every time, as US
Mountain civil time, or NIL."
  (when (and (numberp millis) (plusp millis))
    (let* ((unix (floor millis 1000))
           (offset (mountain-offset unix)))
      (multiple-value-bind (second minute hour day month year)
          (decode-universal-time (+ unix nlk:+unix-epoch+ offset) 0)
        (declare (ignore second))
        (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d ~a"
                year month day hour minute (if (= offset -21600) "MDT" "MST"))))))

(defun now-ms ()
  "Now, in the feed's own reckoning: milliseconds since the Unix epoch."
  (* 1000 (nlk:unix-now)))

;;; --- one feature as a value ----------------------------------------------------

(defun reference-text (match reference)
  "What one character REFERENCE (the text between & and ;) reads as, or MATCH
when it names no character. A no-break space is a space, so the whitespace
pass folds it like any other."
  (let ((code (cond ((char/= #\# (char reference 0)) (gethash reference +entities+))
                    ((char-equal #\x (char reference 1))
                     (parse-integer reference :start 2 :radix 16))
                    (t (parse-integer reference :start 1)))))
    (cond ((or (null code) (not (< 0 code char-code-limit)) (<= #xD800 code #xDFFF)) match)
          ((= code 160) " ")
          (t (string (code-char code))))))

(defun plain (text)
  "TEXT with its HTML dropped and its entities read, or NIL."
  (when (and (stringp text) (plusp (length text)))
    (let ((clean (cl-ppcre:regex-replace-all "(?i)<br[^>]*>|</p>|</div>" text (string #\Newline))))
      (setf clean (cl-ppcre:regex-replace-all "(?i)<[^>]+>" clean " "))
      ;; One pass, so an escaped &amp;bull; reads as the six characters &bull;.
      (setf clean (cl-ppcre:regex-replace-all "&(#[0-9]+|#[xX][0-9a-fA-F]+|[A-Za-z][A-Za-z0-9]*);"
                                               clean #'reference-text :simple-calls t))
      (setf clean (cl-ppcre:regex-replace-all "[ 	]+" clean " "))
      (setf clean (cl-ppcre:regex-replace-all (format nil "~c{2,}" #\Newline)
                                               clean (string #\Newline)))
      (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) clean)))
        (and (plusp (length trimmed)) trimmed)))))

(defun clip (text limit)
  (when text
    (if (> (length text) limit)
        (concatenate 'string (subseq text 0 limit) "...")
        text)))

(defun summary (feature now-ms)
  "One COtrip feature as a plist the answer is written from."
  (let* ((props (feature-props feature))
         (report (feature-report feature))
         (description (nlk:json-value report :object "eventDescription"))
         (id (nlk:json-value props :string "id"))
         (headline (plain (or (nlk:json-value props :string "title")
                               (nlk:json-value description :string "descriptionHeader"))))
         (detail (plain (or (nlk:json-value description :string "descriptionFull")
                            (nlk:json-value props :string "description")))))
    (list :id id
          :when (timing feature now-ms)
          :direction (direction feature)
          :milepoints (milepoints feature)
          :headline (or headline "")
          :detail (if (and detail (not (equal detail headline))) (clip detail 240) nil)
          :windows (mapcar (lambda (window)
                             (format nil "~a to ~a" (stamp (car window)) (stamp (cdr window))))
                           (schedule-windows feature))
          :updated (stamp (nlk:json-value props :number "updated"))
          :source (if (id-starts-with-p "Waze" id) "Waze via COtrip" "CDOT")
          :map (and id (format nil "https://www.cotrip.org/events/~a" id)))))

;;; --- one corridor, one query ---------------------------------------------------

(defun when-rank (when)
  (cond ((equal when "now") 0) ((equal when "upcoming") 1) (t 2)))

(defun collect (spec layers &key include-ended (now (now-ms)))
  "SPEC's corridor, LAYERS, as (LAYER-NAME . ITEMS) in the order asked for."
  ;; One GET a layer, every feature of any other route dropped, then the mile
  ;; point box: the plugin's own filter, kept.
  (loop for name in layers
        collect (cons name
                      (let ((items
                              (loop for feature across (fetch-features (layer-classification name))
                                    when (and (equal (nlk:json-value (feature-props feature) :string "route")
                                                      (getf spec :route))
                                              (overlaps-p (milepoints feature)
                                                          (getf spec :min) (getf spec :max)))
                                      collect (summary feature now))))
                        (setf items (stable-sort items (lambda (a b)
                                                         (< (when-rank (getf a :when))
                                                            (when-rank (getf b :when))))))
                        (unless include-ended
                          (setf items (remove-if (lambda (item) (equal (getf item :when) "ended")) items)))
                        (when (> (length items) (setting :max-items))
                          (setf items (subseq items 0 (setting :max-items))))
                        items))))

(defun render-item (item)
  (let* ((miles (sort (copy-list (getf item :milepoints)) #'<))
         (where (if miles (format nil "MP ~{~,1f~^ to ~}" miles) "mile point unstated")))
    (format nil "  [~a] ~a, ~a: ~a~@[~%~@[    ~a~]~]~@[  (~{~a~^; ~})~]~@[  updated ~a~]~@[~%    ~a~]~%"
            (getf item :when) (getf item :direction) where
            (getf item :headline)
            (and (plusp (length (getf item :detail))) (getf item :detail))
            (getf item :windows)
            (getf item :updated)
            (getf item :map))))

(defun render (spec grouped now)
  "The whole answer as text: a heading, a section a layer, one caveat."
  (with-output-to-string (out)
    (format out "~a~%COtrip via CDOT, queried ~a.~2%"
            (getf spec :label) (stamp now))
    (dolist (entry grouped)
      (let ((title (or (cdr (assoc (car entry) +layer-titles+ :test #'string=)) (car entry)))
            (items (cdr entry)))
        (if (null items)
            (format out "~a: none~%" title)
            (progn (format out "~a (~d)~%" title (length items))
                   (dolist (item items) (princ (render-item item) out))))))
    (format out "~%CDOT's active flag is true for future scheduled work, so the tag comes from the schedule. Waze reports are CDOT's republication of unverified crowd reports, not CDOT-confirmed incidents.~%")))
