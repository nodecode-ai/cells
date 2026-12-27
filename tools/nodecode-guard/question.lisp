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
(defvar *said-answering* nil "True once this shell's subscription said that it answers.")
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
             (format nil "~a ~a" (gethash "title" question) (choice-label question choice)))
    (error (e) (format nil "The answer was not sent: ~a" e))))

(defun board-facts (question) (gethash "facts" question))

(defun choice-label (question choice)
  "CHOICE as QUESTION's own words name it, or CHOICE itself."
  (let* ((facts (board-facts question)) (labels (and facts (gethash "labels" facts))))
    (or (and labels (gethash choice labels)) choice)))

(defun question-choice-note (choice)
  (cond ((string= choice +allow-once+) "this one time")
        ((string= choice +allow-hour+) "every agent, then it closes")
        ((string= choice +deny+) "the agent is told no")
        (t "")))

(defun title-segs (question)
  "QUESTION's one line, its subject (what a press would open) set off from it."
  (let ((facts (board-facts question)))
    (if facts
        (list (nle::seg (gethash "before" facts) :foreground)
              (nle::make-seg :text (gethash "subject" facts) :tone :primary :underline t :bold t)
              (nle::seg (gethash "after" facts) :foreground))
        (list (nle::make-seg :text (gethash "title" question) :tone :foreground :bold t)))))

(defun capped (text most width)
  "TEXT in lines of WIDTH, at most MOST of them, the last ending in ... when there were more."
  (let ((lines (loop for line in (uiop:split-string (string-right-trim '(#\Newline #\Space) (or text "")) :separator '(#\Newline))
                     append (nle::wrapped-lines line width))))
    (cond ((equal "" (string-trim " " (or text ""))) '())
          ((<= (length lines) most) lines)
          ((plusp most)
           (let ((last (nth (1- most) lines)))
             (append (subseq lines 0 (1- most)) (list (format nil "~a ..." (subseq last 0 (min (length last) (max 0 (- width 4))))))))))))

(defun path-rows (facts width most)
  "FACTS' paths, each with its size, in columns over WIDTH: at most MOST rows, or
one, the last saying how many are left out."
  (let* ((cells (map 'list (lambda (item) (format nil "~a~@[  ~a~]" (gethash "name" item) (let ((size (gethash "size" item))) (and (plusp (length size)) size))))
                     (or (gethash "items" facts) #())))
         (unlisted (or (gethash "more" facts) 0)) (wide (+ 3 (reduce #'max cells :key #'length :initial-value 0)))
         (columns (max 1 (floor (+ width 3) wide))) (whole (ceiling (length cells) columns))
         (all (and (zerop unlisted) (<= whole most))) (one (and (not all) (<= most 1)))
         (shown (min (length cells) (cond (all (length cells)) (one (max 1 (1- columns))) (t (* columns (1- most))))))
         (more (+ unlisted (- (length cells) shown))) (left (format nil "and ~:d more" more)))
    (flet ((row (cells) (format nil "~{~va~}" (loop for cell in cells append (list wide cell)))))
      (if one
          (list (concatenate 'string (row (subseq cells 0 shown)) left))
          (append (loop for start from 0 below shown by columns
                        collect (string-right-trim " " (row (subseq cells start (min shown (+ start columns))))))
                  (when (plusp more) (list left)))))))

(defun opened-rows (facts width room)
  "What a question's list shows, at most ROOM rows: its paths, where they are, its
command. The answers stand under it and must stay in sight, so a short window
gets less of each."
  (loop with whole = (length (path-rows facts width 1000))
        for ((gap about-most command-most) . less) on '((1 2 3) (1 1 2) (0 1 1) (0 0 1))
        for about = (capped (gethash "about" facts) about-most width)
        for command = (capped (gethash "command" facts) command-most width)
        for paths = (path-rows facts width (- room gap (if command gap 0) (length about) (length command)))
        for rows = (append (when (plusp gap) (list "")) paths about (when (and command (plusp gap)) (list "")) command)
        when (or (null less) (and (<= (length rows) room) (>= (length paths) (min 3 whole))))
          return (subseq rows 0 (min (max 0 room) (length rows)))))

(defun question-lines (question width room expanded)
  "QUESTION's line and its note, at most ROOM painted rows of WIDTH; EXPANDED, what
it is about under them. One with no facts has its detail there from the start."
  (let* ((facts (board-facts question)) (note (and facts (gethash "note" facts))) (title (title-segs question))
         (beside (and (plusp (length note)) (<= (+ (length (nle::segs-text title)) 3 (length note)) width)))
         (head (cond (beside (list (append title (list (nle::seg (format nil "   ~a" note) :muted)))))
                     ((plusp (length note)) (list title (list (nle::seg note :muted))))
                     (t (list title))))
         (room (- room (length head))))
    (append head
            (mapcar (lambda (line) (if (string= "" line) '() (list (nle::seg line :muted))))
                    (cond ((null facts) (let ((detail (capped (gethash "detail" question) (min 6 (1- room)) width))) (and detail (cons "" detail))))
                          (expanded (opened-rows facts width room)))))))

(defun question-context (model question)
  (format nil "~:[another chat~;this chat~]  ~ds left"
          (equal (gethash "session_id" question) (nle::chat-model-session-id model)) (seconds-left question)))

(defun question-rows (model question expanded)
  "QUESTION-LINES as MODEL's window has room for them: a panel is twenty rows at
most, eight of them its frame, and its answers."
  (question-lines question (max 20 (nle::docked-panel-room (nle::chat-model-term-width model)))
                  (- (min 20 (- (nle::chat-model-term-height model) 5)) 8 (length (gethash "choices" question))) expanded))

(defun open-question (model question &key expanded)
  "Put QUESTION up in MODEL's shell, its list open when EXPANDED."
  (let* ((choices (coerce (gethash "choices" question) 'list))
         (rows (loop for choice in choices
                     collect (nle::make-picker-row :label (choice-label question choice) :detail (question-choice-note choice) :value choice)))
         (no (or (position +deny+ choices :test #'string=) (1- (length choices)))) (more (board-facts question)))
    (flet ((window () (list (nle::chat-model-term-width model) (nle::chat-model-term-height model))))
      (let ((fitted (window)))
        (nle::open-picker-dialog
         model "Waiting on you" rows
         (lambda (model choice) (answer-question model question choice))
         :kind :question :title-tone :approval :context (question-context model question)
         :selection no :option-marker t
         :summary-rows (question-rows model question expanded)
         :footer-hints `(("up/down" . "choose") ("enter" . "answer") ,@(when more `(("i" . ,(if expanded "less" "more")))) ("esc" . "deny"))
         :on-cancel (lambda (model) (answer-question model question (nth no choices)))
         :on-detail (when more
                      (lambda (model value) (declare (ignore value)) (open-question model question :expanded (not expanded)) nil))
         :on-tick (lambda (model dialog)
                    (let ((now (question-context model question)) (changed nil))
                      (unless (equal fitted (window))
                        (setf fitted (window) (nle::picker-dialog-summary-rows dialog) (question-rows model question expanded) changed t))
                      (unless (string= now (nle::picker-dialog-context dialog))
                        (setf (nle::picker-dialog-context dialog) now changed t))
                      changed)))))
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
  (setf *said-answering* t)
  (let ((*subscribing* t)) (funcall next ws session-ids)))

(defun say-answering (model)
  "Subscribe MODEL's shell again when it did so before these hooks stood. A shell
attaches first and loads its folder behind that, and the gateway puts a question
only to one that said it answers. A link's first replay is in when its frames
have a number, so a subscription still on its way is waited for."
  (when (and (not *said-answering*) (nle::gateway-model-ws model) (nle::gateway-model-last-sequence model))
    (setf *said-answering* t)
    ;; a link that broke says it as it comes back
    (ignore-errors (nle::send-subscribe (nle::gateway-model-ws model) (nle::subscription-entries model)))))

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
    (when shell (say-answering model))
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
