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
;;;;   192.0.2.0/24        any IPv4 address in that block
;;;;   2001:db8::1         that IPv6 address (written bare or in brackets)
;;;; A loopback, private or link-local address, or localhost, is reached only
;;;; through an entry that names it or its block: a wildcard never does.

(in-package #:nodecode-nuclei)

(defun ipv4 (text)
  "TEXT's four octets as one integer, or NIL when TEXT is no dotted IPv4."
  (let ((parts (uiop:split-string text :separator ".")))
    (and (= 4 (length parts))
         (every (lambda (part)
                  (and (<= 1 (length part) 3) (every #'digit-char-p part)
                       (<= (parse-integer part) 255)))
                parts)
         (reduce (lambda (sum part) (+ (* sum 256) (parse-integer part))) parts :initial-value 0))))

(defun ipv6-p (text)
  "True when TEXT reads as an IPv6 literal: hex groups and colons."
  (and (find #\: text)
       (every (lambda (c) (or (digit-char-p c 16) (member c '(#\: #\.)))) text)))

(defun in-block-p (address base bits)
  "True when the IPv4 integer ADDRESS is in BASE/BITS."
  (let ((mask (ash (1- (ash 1 bits)) (- 32 bits))))
    (= (logand address mask) (logand base mask))))

(defparameter +internal-blocks+
  '(("0.0.0.0" 8) ("10.0.0.0" 8) ("100.64.0.0" 10) ("127.0.0.0" 8) ("169.254.0.0" 16)
    ("172.16.0.0" 12) ("192.168.0.0" 16))
  "The IPv4 blocks that are this machine, a private network or link-local.")

(defun internal-p (host)
  "True when HOST is localhost, a loopback, private or link-local address,
or a name under .localhost, .local or .internal."
  (let ((v4 (ipv4 host)))
    (cond (v4 (some (lambda (block) (in-block-p v4 (ipv4 (first block)) (second block)))
                    +internal-blocks+))
          ((ipv6-p host)
           (let ((low (string-downcase host)))
             (or (member low '("::1" "::" "0:0:0:0:0:0:0:1") :test #'string=)
                 (uiop:string-prefix-p "fe8" low) (uiop:string-prefix-p "fe9" low)
                 (uiop:string-prefix-p "fea" low) (uiop:string-prefix-p "feb" low)
                 (uiop:string-prefix-p "fc" low) (uiop:string-prefix-p "fd" low)
                 (uiop:string-prefix-p "::ffff:" low))))
          (t (or (string= host "localhost")
                 (some (lambda (suffix) (uiop:string-suffix-p host suffix))
                       '(".localhost" ".local" ".internal")))))))

(defun bare (text)
  "TEXT lowered, trimmed, without IPv6 brackets or a trailing dot."
  (string-right-trim "." (string-trim "[]" (string-downcase (nlk:trimmed text)))))

(defun entry-matches-p (entry host)
  "True when the scope ENTRY covers HOST, both already bare."
  (let ((slash (position #\/ entry)))
    (cond (slash
           (let ((base (ipv4 (subseq entry 0 slash)))
                 (bits (parse-integer entry :start (1+ slash) :junk-allowed t))
                 (address (ipv4 host)))
             (and base address bits (<= 0 bits 32) (in-block-p address base bits))))
          ((uiop:string-prefix-p "*." entry)
           (and (not (internal-p host))
                (uiop:string-suffix-p host (subseq entry 1))
                (> (length host) (1- (length entry)))))
          (t (string= entry host)))))

(defun scope-entries ()
  "The section's scope, each entry bare."
  (remove "" (mapcar #'bare (setting :scope)) :test #'string=))

(defun url-host (target)
  "The host of TARGET, a URL (scheme://host[:port]/...) or a bare
host[:port], lowered and without brackets."
  (let* ((text (nlk:trimmed target))
         (scheme (search "://" text))
         (rest (if scheme (subseq text (+ scheme 3)) text))
         (rest (subseq rest 0 (or (position-if (lambda (c) (member c '(#\/ #\? #\#))) rest) (length rest))))
         (rest (subseq rest (1+ (or (position #\@ rest :from-end t) -1)))))
    (bare (cond ((and (plusp (length rest)) (char= #\[ (char rest 0)))
                 (subseq rest 0 (or (position #\] rest) (length rest))))
                ((= 1 (count #\: rest)) (subseq rest 0 (position #\: rest)))
                (t rest)))))

(defun in-scope (target &key (what "target"))
  "TARGET when its host is inside the section's scope, else a refusal that
says why and who can change it. => the host."
  (let ((host (url-host target))
        (entries (scope-entries)))
    (when (zerop (length host))
      (fail "~a ~s names no host" what target))
    (when (null entries)
      (fail "the nuclei section's scope is empty, so Nuclei may test no target yet. Only the operator can set it: list the hosts, *.domains, addresses or IPv4 blocks they are authorized to test under \"nuclei\": {\"scope\": [...]} in config.jsonc"))
    (unless (some (lambda (entry) (entry-matches-p entry host)) entries)
      (fail "~a ~a is outside the nuclei section's scope (~{~a~^, ~}). Test only what the operator is authorized to test; ask them to add it to scope if it should be"
            what host entries))
    host))
