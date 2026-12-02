;;;; scope.lisp --- which targets the operator has said this cell may test.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Nuclei sends traffic to the target itself, so a call reaches only hosts
;;;; the nuclei section's scope lists. The scope is the operator's statement of
;;;; what they are authorized to test; the model cannot widen it, and an empty
;;;; scope refuses every target.
;;;;
;;;; An entry is one of:
;;;;   example.com         that host only
;;;;   *.example.com       any host under it (not example.com itself)
;;;;   192.0.2.10          that IPv4 address
;;;;   192.0.2.0/24        any IPv4 address in that block (/1 to /32)
;;;;   2001:db8::1         that IPv6 address, in any of its spellings
;;;;   2001:db8::/32       any IPv6 address in that block (/1 to /128)
;;;; A loopback, private, link-local or otherwise internal address, or
;;;; localhost, is reached only through an entry that names it or its block:
;;;; a wildcard never does. An entry that does not parse matches nothing.
;;;;
;;;; A target is read strictly: a URL (scheme://host[:port][/path]) or a bare
;;;; host[:port]. Userinfo (user@host), a backslash, whitespace or a control
;;;; character anywhere refuses it, so no spelling can make the host this
;;;; file checks differ from the host the tool connects to.

(in-package #:nodecode-nuclei)

(defun ipv4 (text)
  "TEXT's four dotted decimal octets as one integer, or NIL."
  (let ((parts (uiop:split-string text :separator ".")))
    (and (= 4 (length parts))
         (every (lambda (part)
                  (and (<= 1 (length part) 3) (every #'digit-char-p part)
                       (<= (parse-integer part) 255)))
                parts)
         (reduce (lambda (sum part) (+ (* sum 256) (parse-integer part))) parts :initial-value 0))))

(defun ipv6 (text)
  "TEXT as one 128-bit integer when it is an IPv6 literal in any of its
spellings (zero-compressed, expanded, an IPv4 tail), or NIL. A zone (%eth0)
is not part of it."
  (let ((double (search "::" text)))
    (when (and double (search "::" text :start2 (1+ double)))
      (return-from ipv6 nil))
    (labels ((groups (part tail-ok)
               (if (zerop (length part))
                   '()
                   (loop for (piece . more) on (uiop:split-string part :separator ":")
                         append (cond ((and (null more) tail-ok (find #\. piece))
                                       (let ((v4 (ipv4 piece)))
                                         (unless v4 (return-from ipv6 nil))
                                         (list (ash v4 -16) (logand v4 #xffff))))
                                      ((and (<= 1 (length piece) 4)
                                            (every (lambda (c) (digit-char-p c 16)) piece))
                                       (list (parse-integer piece :radix 16)))
                                      (t (return-from ipv6 nil)))))))
      (let* ((head (groups (if double (subseq text 0 double) text) (not double)))
             (tail (and double (groups (subseq text (+ double 2)) t)))
             (count (+ (length head) (length tail)))
             (all (cond ((and double (< count 8))
                         (append head (make-list (- 8 count) :initial-element 0) tail))
                        ((and (not double) (= count 8)) head))))
        (and all (reduce (lambda (sum group) (+ (* sum 65536) group)) all :initial-value 0))))))

(defun in-block-p (address base bits width)
  "True when ADDRESS is in BASE/BITS, both WIDTH-bit integers."
  (let ((mask (ash (1- (ash 1 bits)) (- width bits))))
    (= (logand address mask) (logand base mask))))

(defparameter +internal-v4+
  '(("0.0.0.0" 8) ("10.0.0.0" 8) ("100.64.0.0" 10) ("127.0.0.0" 8) ("169.254.0.0" 16)
    ("172.16.0.0" 12) ("192.0.0.0" 24) ("192.168.0.0" 16) ("198.18.0.0" 15)
    ("224.0.0.0" 4) ("240.0.0.0" 4))
  "IPv4 blocks that are this machine, a private or shared network,
link-local, multicast or reserved.")

(defun internal-v4-p (address)
  "True when the IPv4 integer ADDRESS is in an internal block."
  (some (lambda (block) (in-block-p address (ipv4 (first block)) (second block) 32)) +internal-v4+))

(defun internal-v6-p (address)
  "True when the IPv6 integer ADDRESS is unspecified, loopback, unique-local,
link- or site-local, multicast, or carries an IPv4 address (mapped,
compatible, NAT64) that is internal or that this file cannot vouch for."
  (let ((v4 (ldb (byte 32 0) address)))
    (or (<= address 1)                                     ; :: and ::1
        (= (ldb (byte 7 121) address) #b1111110)           ; fc00::/7
        (= (ldb (byte 9 119) address) #b111111101)         ; fe80::/10, fec0::/10
        (= (ldb (byte 8 120) address) #xff)                ; ff00::/8
        (zerop (ldb (byte 96 32) address))                 ; ::a.b.c.d, compatible
        (and (= (ldb (byte 96 32) address) #xffff)         ; ::ffff:a.b.c.d, mapped
             (internal-v4-p v4))
        (and (= (ldb (byte 96 32) address) #x0064ff9b0000000000000000) ; 64:ff9b::/96
             (internal-v4-p v4)))))

(defun internal-p (host)
  "True when HOST is localhost or an internal address (see above), or a
name under .localhost, .local or .internal. A zoned IPv6 address is
link-local by definition."
  (let ((v4 (ipv4 host))
        (v6 (ipv6 host)))
    (cond ((find #\% host) t)
          (v4 (internal-v4-p v4))
          (v6 (internal-v6-p v6))
          (t (or (string= host "localhost")
                 (some (lambda (suffix) (uiop:string-suffix-p host suffix))
                       '(".localhost" ".local" ".internal")))))))

(defun hostname-p (text)
  "True when TEXT is a DNS name: ASCII letters, digits, hyphens and
underscores in non-empty dot-separated labels."
  (and (plusp (length text))
       (every (lambda (label)
                (and (plusp (length label))
                     (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (find c "-_"))) label)))
              (uiop:split-string text :separator "."))))

(defun bare (text)
  "TEXT lowered and trimmed, without IPv6 brackets or a trailing dot."
  (string-right-trim "." (string-trim "[]" (string-downcase (nlk:trimmed text)))))

(defun address-block (entry)
  "ENTRY as (BASE BITS WIDTH) when it is a well-formed IPv4 or IPv6 block,
else NIL: a mask of 0 or past the width, or anything after it, is malformed."
  (let* ((slash (position #\/ entry))
         (mask (and slash (subseq entry (1+ slash))))
         (bits (and mask (plusp (length mask)) (<= (length mask) 3) (every #'digit-char-p mask)
                    (parse-integer mask)))
         (v4 (and bits (ipv4 (subseq entry 0 slash))))
         (v6 (and bits (not v4) (ipv6 (subseq entry 0 slash)))))
    (cond ((and v4 (<= 1 bits 32)) (list v4 bits 32))
          ((and v6 (<= 1 bits 128)) (list v6 bits 128)))))

(defun entry-matches-p (entry host)
  "True when the scope ENTRY covers HOST, both already bare."
  (cond ((find #\/ entry)
         (let ((block (address-block entry)))
           (and block
                (let ((address (if (= 32 (third block)) (ipv4 host) (and (not (find #\% host)) (ipv6 host)))))
                  (and address (in-block-p address (first block) (second block) (third block)))))))
        ((uiop:string-prefix-p "*." entry)
         (and (hostname-p (subseq entry 2))
              (hostname-p host)
              (not (ipv4 host))
              (not (internal-p host))
              (uiop:string-suffix-p host (subseq entry 1))
              (> (length host) (1- (length entry)))))
        ((ipv4 entry) (eql (ipv4 entry) (ipv4 host)))
        ((ipv6 entry) (and (not (find #\% host)) (eql (ipv6 entry) (ipv6 host))))
        (t (and (hostname-p entry) (string= entry host)))))

(defun scope-entries ()
  "The section's scope, each entry bare."
  (remove "" (mapcar #'bare (setting :scope)) :test #'string=))

(defun scheme-end (text)
  "The index just past TEXT's scheme:// when TEXT opens with one, else NIL."
  (let ((colon (search "://" text)))
    (and colon (plusp colon)
         (alpha-char-p (char text 0))
         (every (lambda (c) (or (alphanumericp c) (find c "+.-"))) (subseq text 0 colon))
         (every (lambda (c) (< (char-code c) 128)) (subseq text 0 colon))
         (+ colon 3))))

(defun url-host (target)
  "The host TARGET names, lowered and without brackets, or NIL when TARGET is
not a plain URL or host[:port]: userinfo, a backslash or a control character
anywhere, a space in the host, a malformed port or a host that is neither a
name nor an address all answer NIL. A space in the path is left to the tool."
  (let ((text (nlk:trimmed (or target ""))))
    (when (or (zerop (length text))
              (find-if (lambda (c) (or (char= c #\\) (< (char-code c) 32) (= (char-code c) 127))) text))
      (return-from url-host nil))
    (let* ((rest (subseq text (or (scheme-end text) 0)))
           (authority (subseq rest 0 (or (position-if (lambda (c) (find c "/?#")) rest) (length rest)))))
      (when (or (zerop (length authority)) (find #\@ authority))
        (return-from url-host nil))
      (multiple-value-bind (host port)
          (cond ((char= #\[ (char authority 0))
                 (let ((close (position #\] authority)))
                   (unless close (return-from url-host nil))
                   (values (subseq authority 1 close)
                           (let ((after (subseq authority (1+ close))))
                             (cond ((zerop (length after)) nil)
                                   ((char= #\: (char after 0)) (subseq after 1))
                                   (t (return-from url-host nil)))))))
                ((> (count #\: authority) 1) (values authority nil))
                ((find #\: authority)
                 (values (subseq authority 0 (position #\: authority))
                         (subseq authority (1+ (position #\: authority)))))
                (t (values authority nil)))
        (when (and port (not (and (<= 1 (length port) 5) (every #'digit-char-p port)
                                  (<= 1 (parse-integer port) 65535))))
          (return-from url-host nil))
        (let* ((host (string-right-trim "." (string-downcase host)))
               (plain (subseq host 0 (or (position #\% host) (length host)))))
          (and (or (ipv4 plain) (ipv6 plain) (and (hostname-p host) (not (find #\% host))))
               host))))))

(defun in-scope (target &key (what "target"))
  "TARGET's host when it is inside the section's scope, else a refusal that
says why and who can change it."
  (let ((host (url-host target))
        (entries (scope-entries)))
    (unless host
      (fail "~a ~s is not a plain URL or host[:port]: userinfo (user@), backslashes, control characters and a space in the host are refused, so the host checked is the host reached"
            what target))
    (when (null entries)
      (fail "the nuclei section's scope is empty, so Nuclei may test no target yet. Only the operator can set it: list the hosts, *.domains, addresses or address blocks they are authorized to test under \"nuclei\": {\"scope\": [...]} in config.jsonc"))
    (unless (some (lambda (entry) (entry-matches-p entry host)) entries)
      (fail "~a ~a is outside the nuclei section's scope (~{~a~^, ~}). Test only what the operator is authorized to test; ask them to add it to scope if it should be"
            what host entries))
    host))
