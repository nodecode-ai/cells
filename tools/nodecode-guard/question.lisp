;;;; question.lisp --- the shell's dialog for a question a turn waits on.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The core keeps the open questions as one board (gateway/questions.lisp) and
;;;; sends it to whoever subscribed saying it answers. The page and the desktop
;;;; app do; this makes the shell one more: the first question open stands where
;;;; the composer was, with its choices, and what was typed waits behind it.
;;;;
;;;; Deny is the row it opens on, and Esc denies: a key meant for the composer
;;;; never allows. An answer given elsewhere, or time running out, takes the
;;;; dialog away. A dialog the person has open is never replaced: a toast says a
;;;; question waits, and it opens after.
;;;;
;;;; These hooks stand in every process that loads the folder; only a shell has
;;;; the model they act on.

(in-package #:nodecode-guard)

(defvar *subscribing* nil "True while the shell's own subscription is written.")
(defvar *board* '() "The open questions, as the gateway last sent them to this shell.")
(defvar *board-skew* 0 "The gateway's clock less this machine's, seconds.")
(defvar *answered-here* '() "The ids this shell answered, until the board drops them.")
(defvar *question-shown* nil "(DIALOG . ID) of the question on screen.")
(defvar *question-rest* 700 "Milliseconds a new question takes no key: one typed for what it covers.")
(defvar *question-since* 0 "When the question on screen came up, internal real time.")
(defvar *question-told* nil "The id a toast said waits behind another dialog.")

(defparameter +unix-epoch+ (encode-universal-time 0 0 0 1 1 1970 0))

(defun unix-now () (- (get-universal-time) +unix-epoch+))

(defun question-id (question) (gethash "question_id" question))

(defun seconds-left (question)
  (max 0 (- (gethash "expires_at" question) (+ (unix-now) *board-skew*))))

(defun take-board (payload)
  "Keep the board PAYLOAD holds."
  (setf *board* (coerce (or (nlk:json-array payload "questions") #()) 'list)
        *board-skew* (let ((now (gethash "now" payload))) (if (integerp now) (- now (unix-now)) 0))
        *answered-here* (intersection *answered-here* (mapcar #'question-id *board*) :test #'equal)))

(defun question-now ()
  "The question to show: the oldest open one this shell has not answered."
  (find-if (lambda (question)
             (and (not (member (question-id question) *answered-here* :test #'equal))
                  (plusp (seconds-left question))))
           *board*))

(defun answer-question (model question choice)
  "Send CHOICE => the notice the composer shows."
  (push (question-id question) *answered-here*)
  (handler-case
      (progn (nle::send-gateway-command (nle::gateway-model-ws model) :answer-question
                                        (nlk:json-object "session_id" (gethash "session_id" question)
                                                         "question_id" (question-id question)
                                                         "answer" choice))
             (format nil "~a: ~a" (gethash "title" question) choice))
    (error (e) (format nil "The answer was not sent: ~a" e))))

(defun question-choice-note (choice)
  (cond ((string= choice +allow-once+) "this one time")
        ((string= choice +allow-hour+) "every agent, then it closes by itself")
        ((string= choice +deny+) "the agent is told no")
        (t "")))

(defun question-lines (question width)
  "QUESTION's title and what it shows, as painted rows of WIDTH, at most eight."
  (let* ((detail (loop for line in (uiop:split-string (or (gethash "detail" question) "") :separator '(#\Newline))
                       append (if (string= "" (string-trim " " line)) (list "") (nle::wrapped-lines line width))))
         (shown (if (> (length detail) 6) (append (subseq detail 0 5) (list "...")) detail)))
    (append (list (list (nle::make-seg :text (gethash "title" question) :tone :foreground :bold t)))
            (when (gethash "detail" question) (list '()))
            (mapcar (lambda (line) (list (nle::seg line :muted))) shown))))

(defun question-context (model question)
  (format nil "~:[another chat~;this chat~]  ~ds left"
          (equal (gethash "session_id" question) (nle::chat-model-session-id model)) (seconds-left question)))

(defun open-question (model question)
  "Put QUESTION up in MODEL's shell."
  (let* ((choices (coerce (gethash "choices" question) 'list))
         (rows (loop for choice in choices
                     collect (nle::make-picker-row :label choice :detail (question-choice-note choice) :value choice)))
         (no (or (position +deny+ choices :test #'string=) (1- (length choices)))))
    (nle::open-picker-dialog
     model "Waiting on you" rows
     (lambda (model choice) (answer-question model question choice))
     :kind :question :title-tone :approval :context (question-context model question)
     :selection no :option-marker t
     :summary-rows (question-lines question (max 20 (nle::docked-panel-room (nle::chat-model-term-width model))))
     :footer-hints '(("up/down" . "choose") ("enter" . "answer") ("esc" . "deny"))
     :on-cancel (lambda (model) (answer-question model question (nth no choices)))
     :on-tick (lambda (model dialog)
                (let ((now (question-context model question)))
                  (unless (string= now (nle::picker-dialog-context dialog))
                    (setf (nle::picker-dialog-context dialog) now)
                    t))))
    (setf *question-since* (get-internal-real-time)
          *question-shown* (cons (nle::chat-model-dialog model) (question-id question)))))

(defun stray-key-p (model msg)
  "Whether MSG is a key pressed before the question in MODEL's shell could be read."
  (and *question-shown* (eq (car *question-shown*) (nle::chat-model-dialog model))
       (typep msg 'nlt:key-press-msg)
       (< (- (get-internal-real-time) *question-since*)
          (* *question-rest* (/ internal-time-units-per-second 1000)))))

(defun settle-question (model)
  "Make MODEL's dialog agree with the board => whether the screen moved."
  (let* ((dialog (nle::chat-model-dialog model)) (question (question-now))
         (shown (and dialog (eq dialog (car *question-shown*)) (cdr *question-shown*))))
    (cond ((and shown question (equal shown (question-id question))) nil)
          (shown (setf (nle::chat-model-dialog model) nil *question-shown* nil)
                 (when question (open-question model question))
                 t)
          ((null question) nil)
          ((null dialog) (open-question model question) t)
          ((not (equal *question-told* (question-id question)))
           (setf *question-told* (question-id question))
           (nle::toast model "An agent waits on your answer. Close this to see the question.")
           t))))

(defun questions-payload (msg)
  "The board MSG brings, or NIL."
  (when (typep msg 'nle::gw-projection-msg)
    (let ((payload (ignore-errors (nlk:sync-message-payload (nle::gw-projection-msg-frame msg)))))
      (and (hash-table-p payload) (equal "organism.questions" (gethash "type" payload)) payload))))

(defun subscribe-answering (next ws session-ids)
  "SEND-SUBSCRIBE's advice: the shell's own subscription is under way."
  (let ((*subscribing* t)) (funcall next ws session-ids)))

(defun send-answering (next ws kind request &rest keys)
  "SEND-GATEWAY-COMMAND's advice: the shell's subscription says it answers."
  (when (and (eq kind :answer-question) (running-process))
    (error "refused by nodecode-guard: a question is the person's to answer, never a call's"))
  ;; only the shell's: a view the gateway folds for a page answers nothing
  (when (and *subscribing* (eq kind :set-session-subscriptions) (hash-table-p request))
    (setf (gethash "answers" request) t))
  (apply next ws kind request keys))

(defun update-asking (next model msg)
  "UPDATE's advice: the board kept, and the dialog made to agree with it."
  (let* ((shell (typep model 'nle::gateway-chat-model)) (board (and shell (questions-payload msg))))
    (cond ((not shell) (funcall next model msg))
          (board
           (take-board board)
           (let ((release (nle::gw-projection-msg-release msg))) (when release (funcall release)))
           (settle-question model)
           (values model nil nil))
          ((stray-key-p model msg) (values model nil t))
          ((or *board* *question-shown*)
           (multiple-value-bind (model command quiet) (funcall next model msg)
             (let ((moved (settle-question model))) (values model command (and quiet (not moved))))))
          (t (funcall next model msg)))))

(nle:define-hook nodecode.evolved::send-subscribe "nodecode-guard" (next ws session-ids)
  (subscribe-answering next ws session-ids))

(nle:define-hook nodecode.evolved::send-gateway-command "nodecode-guard" (next ws kind request &rest keys)
  (apply #'send-answering next ws kind request keys))

(nle:define-hook nle:update "nodecode-guard" (next model msg)
  (update-asking next model msg))
