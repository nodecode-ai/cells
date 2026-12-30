;;;; team-test.lisp --- bots a person names together work one task, the thread their board.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A thread whose bots hold slots is a team's board: every line said there
;;;; reaches the turn running there, a peer is let in whatever this bot's
;;;; allowed_users say, a post keeps the slot its poster holds, a score comes
;;;; from the scorer alone, and each scorer's best measured result writes its
;;;; task's one answer.

(in-package #:nodecode.test)

(defmacro with-team-thread ((host thread &key (self "999") peers) &body body)
  "Run BODY with HOST a bare test host speaking as SELF, whose THREAD has
PEERS, ((ID . NAME) ...), beside it and every bot in the slot the order
names; forget the thread after."
  `(let ((,host (test-host :name "team-lanes" :platform (test-platform :threads t)
                           :executor (nck:make-recording-executor :responses (replies "p1" "p2" "p3" "p4")))))
     (setf (nck:host-policy ,host) (channel-policy :allowed-channels '("100") :self-id ,self
                                                   :allowed-users '("u1")
                                                   :channel-match :discord
                                                   :mention-target ,self
                                                   :mention-test #'nck:discord-mention-p))
     (unwind-protect
          (progn
            (nck::note-thread-peers ,host ,thread ,peers)
            (setf (gethash (cons "test" ,thread) nck::*thread-slots*)
                  (cons ,self (mapcar #'car ,peers)))
            ,@body)
       (nck::forget-board ,host ,thread)
       (remhash (cons "test" ,thread) nck::*thread-peers*)
       (remhash (cons "test" ,thread) nck::*talk-wakes*))))

(defun said-in-thread (host text &key (user "777") (bot t) (message "9") (name "alpha"))
  "A line USER said in thread 42 of channel 100, marked a peer's where it is one."
  (nck::mark-peer host (test-candidate :is-bot bot :user user :user-name name :thread "42"
                                       :parent "100" :message message :text text)))

(defun running-thread-lane (host &optional (turn "turn-1"))
  "HOST's lane in thread 42, running TURN."
  (let ((lane (nck:intern-lane (nck:host-lanes host) "chat-100-t42-m5"
                               :target '(:channel-id "100" :thread-id "42")
                               :trigger-message-id "5")))
    (setf (nck:lane-active-turn-id lane) turn)
    lane))

(deftest channel-team-slots-follow-the-order-the-person-named ()
  ;; Each kit reads the same message, so each numbers the bots alike: by
  ;; where the text names them, this one included. A later ask that names
  ;; another bot adds it at the end; no bot ever moves from its place.
  (is (equal '("3" "1" "2") (nck::mention-order "<@3> then <@!1> and <@2>" '("1" "2" "3"))))
  (is (equal '("2" "1") (nck::mention-order "only <@2>" '("1" "2"))) "an id the text never names goes last")
  ;; A role ping names none of them: each bot gives its own id first, and
  ;; all must still reach one order.
  (let ((order (nck::mention-order "<@&5> go" '("100" "9" "30"))))
    (is (equal '("9" "30" "100") order) "ids the text never names go by id, whichever comes first"))
  (is (equal '("30" "9" "100") (nck::mention-order "<@30> <@&5> go" '("100" "9" "30"))))
  (let ((host (test-host :name "team-slots")))
    (setf (nck:host-policy host) (channel-policy :self-id "999"))
    (unwind-protect
         (flet ((ask (text bots)
                  (naming-bots (test-candidate :thread "61" :parent "100" :text text) bots)))
           (let ((slots (nck::note-thread-slots host "61" (ask "<@777> <@999> <@888> go"
                                                                '(("777" . "alpha") ("888" . "beta"))))))
             (is (equal '("777" "999" "888") slots) "slots are the order the person named the bots in"))
           (let ((slots (nck::note-thread-slots host "61" (ask "<@555> <@999> <@888> more"
                                                                '(("555" . "new") ("888" . "beta"))))))
             (is (equal '("777" "999" "888" "555") slots) "a later ask adds a bot at the end and moves none"))
           (is (= 2 (nck::slot-of host "61" "999"))))
      (nck::forget-board host "61"))))

(deftest channel-team-a-peer-passes-the-user-gate-in-its-thread ()
  ;; A bot that lets in only its people still hears the peers a person called
  ;; in beside it -- there, and only as peers: a bot it never met stays out.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((policy (nck:host-policy host)))
      (is (eq :observe (nck:decide-inbound policy (said-in-thread host "noted"))) "a peer's line is context")
      (is (eq :answer (nck:decide-inbound policy (said-in-thread host "<@999> your turn"))) "and its mention an ask")
      (let ((stranger (said-in-thread host "<@999> your turn" :user "555")))
        (is (eq :reject (nck:decide-inbound policy stranger)) "a bot that is no peer is refused")))))

(deftest channel-team-a-peers-ask-continues-the-thread-lane ()
  ;; A peer's line that names this bot is the thread's conversation: it goes
  ;; to the lane in that thread, never to a fork blind to its work.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host)))
      (is (eq lane (nck::conversation-lane host (said-in-thread host "<@999> look at this")))))))

(deftest channel-team-a-line-said-in-the-thread-reaches-the-running-turn ()
  ;; While this bot's turn runs in a team's thread, a peer's line and a
  ;; person's line said to someone else steer it, framed as what they are;
  ;; a settled lane keeps them as the context of its next ask.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host))
          (steered '()))
      ;; A room that takes a mention, as #general does for most bots.
      (setf (nck::inbound-policy-require-mention (nck:host-policy host)) t)
      (with-stubbed-fdefinition (nck::continue-lane (host lane ask &key heard)
                                  (push (list lane ask heard) steered))
        (is (eq :observe (nck:handle-candidate host (said-in-thread host "**CLAIM** s2 · bisect the config loader"))))
        (is-present (heard (first steered)) "a peer's post steered the running turn"
          (is (eq lane (first heard)))
          (is (search "A CLAIM post from your peer s2, alpha" (nck::ask-prompt (second heard))))
          (is (search "bisect the config loader" (nck::ask-prompt (second heard))))
          (is (null (nck::ask-message-id (second heard))) "and binds no address"))
        (nck:handle-candidate host (said-in-thread host "alpha, check the tests too"
                                                   :user "u1" :bot nil :message "10" :name "alice"))
        (is (= 2 (length steered)) "a person's line said to someone else steered it too")
        (is (search "to someone else" (nck::ask-prompt (second (first steered)))))
        (is (notany #'third steered) "a board post or a person's line is nothing to reply to")
        (nck:handle-candidate host (said-in-thread host "**ADOPT** s2 · score 1/2 · reran it" :message "12"))
        (is (= 2 (length steered)) "an ADOPT waits for the next ask")
        (nck:handle-candidate host (said-in-thread host "my whole answer" :message "13"))
        (is (= 3 (length steered)) "a peer's untagged line steers it: the turn builds on it")
        (is (search "Your answer goes up as a reply to it" (nck::ask-prompt (second (first steered)))))
        (is (equal "13" (third (first steered))) "the line the answer of the turn it steers in replies to")
        (setf (nck:lane-active-turn-id lane) nil)
        (nck:handle-candidate host (said-in-thread host "done here" :message "11"))
        (is (= 3 (length steered)) "a settled lane is not steered")
        (setf (nck::lane-heard-line lane) nil)))))

(deftest channel-team-a-final-answer-closes-the-talk ()
  ;; A peer's final answer reaches the turn running in its thread once, as
  ;; what it is; after it a peer's line neither steers nor wakes this bot,
  ;; until a person types again. Before it, every line of a peer's steers the
  ;; running turn: no count of steers runs out.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host))
          (steered '()))
      (setf (nck::inbound-policy-require-mention (nck:host-policy host)) t)
      (with-stubbed-fdefinition (nck::continue-lane (host lane ask &key heard)
                                  (push (list lane ask heard) steered))
        (is (eq :observe (nck:handle-candidate
                          host (said-in-thread host (format nil "<@u1> **Final answer**~%the cache it is")
                                               :message "20"))))
        (is-present (heard (first steered)) "the final answer reaches the running turn"
          (is (search "posted the thread's final answer" (nck::ask-prompt (second heard)))))
        (is (nck::talk-closed-p host "42"))
        (nck:handle-candidate host (said-in-thread host "one more thought" :message "21"))
        (is (= 1 (length steered)) "a peer's line after it steers nothing")
        (is (eq :observe (nck:handle-candidate host (said-in-thread host "<@999> and you?" :message "22"))) "and its ask wakes no one")
        (is (= 1 (length steered)))
        (nck:handle-candidate host (said-in-thread host "alpha, one more" :user "u1" :bot nil
                                                   :message "23" :name "alice"))
        (is (not (nck::talk-closed-p host "42")) "a person's line opens a new talk")
        (let ((before (length steered)))
          (loop for message from 24 below 38
                do (nck:handle-candidate host (said-in-thread host "and the TTL" :message (princ-to-string message))))
          (is (= 14 (- (length steered) before)) "past a dozen, a peer's line still steers the running turn"))
        (is (search "which wakes it" (nck::ask-prompt (second (first steered)))) "as a line its answer replies to")
        (setf (nck::lane-heard-line lane) nil)))))

(deftest channel-team-a-post-keeps-the-slot-its-poster-holds ()
  ;; A post reads as its tag, slot, score and words; it is kept once, and
  ;; only in the slot its poster holds.
  (is (equal '("FINDING" 2 "4/5" "narrowed it to the cache" nil)
             (multiple-value-list (nck::parse-board-line "**FINDING** s2 · score 4/5 · narrowed it to the cache"))))
  (is (equal '("CLAIM" 3 nil "the parser" nil)
             (multiple-value-list (nck::parse-board-line "**CLAIM** s3 · the parser"))))
  (is (null (nck::parse-board-line "FINDING s2: nope")))
  (is (= 4/5 (nck::score-value "4/5")))
  (is (= -12.5d0 (nck::score-value "-12.5")))
  (is (null (nck::score-value "fast")))
  (is (equal "7/9" (nck::scorer-score (format nil "running~%score: 7/9~%ok 3 4"))) "a score line wins")
  (is (equal "12" (nck::scorer-score (format nil "a 3~%12~%~%"))) "else the last line, wholly a number")
  (is (equal "7/9" (nck::scorer-score (format nil "ok~% 7/9 ~c~%" #\Return))) "blanks around it are no part of it")
  (is (null (nck::scorer-score (format nil "a 3~%took 12~%"))) "a last line that is not wholly a score is none")
  (is (null (nck::scorer-score (format nil "10/10~%cat: /proc/2714128/environ: No such file or directory~%"))) "a pid on the last line is no score")
  (is (null (nck::scorer-score (format nil "ok~%0/0~%"))) "N/0 has no value, so it is none")
  (is (equal "14/14" (nck::scorer-score (format nil "wrote /tmp/work/score-141/7.log~%14/14"))) "a path that holds score- is no score line")
  (is (equal "4/5" (nck::scorer-score (format nil "Score=4/5~%done"))) "score= counts, in any case")
  (is (equal "5" (nck::scorer-score (format nil "highscore: 9~%5"))) "score must start a word")
  (is (nck::scorer-cut-p :timeout) "the bound's own cut is a cut")
  (is (nck::scorer-cut-p 124) "a timeout inside the command is a cut")
  (is (nck::scorer-cut-p 143) "a signal's exit is a cut")
  (is (not (nck::scorer-cut-p 1)) "a failing scorer still scores")
  (is (not (nck::scorer-cut-p 0)))
  (with-team-thread (host "42" :peers '(("777" . "alpha") ("888" . "beta")))
    (is (nck::note-board-post host (said-in-thread host "**FINDING** s2 · score 3/5 · a")))
    (let ((again (said-in-thread host "**FINDING** s2 · score 3/5 · a"))
          (impostor (said-in-thread host "**SOLVED** s3 · score 5/5 · me" :message "12")))
      (is (null (nck::note-board-post host again)) "the same message is kept once")
      (is (null (nck::note-board-post host impostor)) "a post in another bot's slot is not kept"))
    (is (= 1 (length (nck::board-posts host "42"))))))

(deftest channel-team-a-scorer-ends-with-its-bound-and-with-its-evaluation ()
  ;; The scorer leads a process group of its own: the bound takes its whole
  ;; tree, and a caller that unwinds -- (eval-interrupt), a stopped turn --
  ;; takes it down. Under `timeout' a scorer's background work held the
  ;; pipe open past the cut, and an interrupted verify left the scorer
  ;; running on, holding the box lock it had taken, with nobody to read it.
  (let ((started (get-internal-real-time)))
    (multiple-value-bind (output code) (nck::run-scorer "sleep 20 & echo begun; sleep 20" nil 0.5)
      (is (eq :timeout code) "the bound fell")
      (is (nck::scorer-cut-p code) "so the run is a cut")
      (is (search "begun" output) "what it printed before the cut is kept")
      (is (< (- (get-internal-real-time) started) (* 5 internal-time-units-per-second)) "its background sleep went with the cut")))
  #-win32
  (let* ((pids (uiop:tmpize-pathname (merge-pathnames "scorer-pids" (uiop:temporary-directory))))
         (caller (bt2:make-thread
                  (lambda ()
                    (catch 'unwound
                      (nck::run-scorer (format nil "sleep 30 & echo $! > '~a'; echo $$ >> '~a'; sleep 30"
                                               (namestring pids) (namestring pids))
                                       nil 60)))
                  :name "board-verify caller"))
         (ids (loop repeat 200
                    for ids = (ignore-errors (mapcar #'parse-integer (uiop:read-file-lines pids)))
                    until (= 2 (length ids))
                    do (sleep 0.05)
                    finally (return ids))))
    (flet ((running-p (pid)
             ;; a zombie waiting on init to reap it has ended
             (and (nlk:pid-live-p pid)
                  (not (search ") Z " (or (ignore-errors
                                           (uiop:read-file-string (format nil "/proc/~d/stat" pid)))
                                          ""))))))
      (is (= 2 (length ids)) "the scorer and its background sleep both started")
      (bt2:interrupt-thread caller (lambda () (throw 'unwound :unwound)))
      ;; Bounded: under UIOP the throw never landed until the scorer ended by itself.
      (is (eq :unwound (sb-thread:join-thread (bt2:thread-native-thread caller) :timeout 5 :default :still-running)) "the verify unwound out of the scorer at once")
      (is (loop repeat 60 thereis (notany #'running-p ids) do (sleep 0.05))
          (format nil "the scorer's tree ended with the verify: ~a" (remove-if-not #'running-p ids)))
      (dolist (id ids)
        (when (running-p id) (ignore-errors (sb-posix:kill id sb-posix:sigkill))))
      (ignore-errors (delete-file pids)))))

(deftest channel-team-the-best-measured-result-writes-the-one-answer ()
  ;; A bot a peer outscored on the same scorer answers silently; a bot with no
  ;; posted score answers for itself; the leader answers; equals go to whoever
  ;; reached the score first; a board nobody measured on folds nothing.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host)))
      (is (equal "mine" (nck::board-answer-text host lane "mine")) "nothing measured: each answers")
      (flet ((post (user slot score message at)
               (nck::record-board-post host "42" (list :kind "FINDING" :slot slot :user user :score score
                                                      :value (nck::score-value score) :message message :at at))))
        (push (list :score "5/5" :value 1 :at 1) (gethash (cons "test" "42") nck::*board-scores*))
        (is (equal "mine" (nck::board-answer-text host lane "mine")) "a verify nobody saw posted ranks nothing")
        (post "777" 2 "4/5" "200" 10)
        (is (equal "mine" (nck::board-answer-text host lane "mine")) "no posted score of our own: we answer for ourselves")
        (post "999" 1 "3/5" "250" 4)
        (is (nck::silent-answer-p (nck::board-answer-text host lane "mine")) "outscored on the same scorer: silent")
        (post "999" 1 "4/5" "300" 5)
        (let ((tied (nck::board-answer-text host lane "mine")))
          (is (nck::silent-answer-p tied) "equals go to the post that came first in the thread, whenever this kit heard it"))
        (post "999" 1 "5/5" "400" 20)
        (is (equal "mine" (nck::board-answer-text host lane "mine")) "this bot's post leads: it answers")))))

(defun person-said (host message text)
  "The person typed TEXT in thread 42 as MESSAGE, counted in its talk as the
kit counts every line there (PEER-RUN)."
  (nck::peer-run host (said-in-thread host text :user "u1" :name "kim" :bot nil :message message)
                 :answer nil))

(deftest channel-team-a-result-folds-only-its-own-tasks-answers ()
  ;; A line the person types opens a task: the results posted before it
  ;; fold none of its answers, so a later question is every bot's to answer
  ;; -- in the thread where a peer led once, every answer after it had
  ;; folded, for the thread's whole life. A peer's wake and an answer whose
  ;; ask has no place belong to the task they came in.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host)))
      (person-said host "100" "fix the sign-in")
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s2 · score 4/5 · half" :message "200")))
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 3/5 · partial" :user "999" :name "self" :message "210")))
      (is-values (text leader) (nck::board-answer-text host lane "mine" "100")
        ((nck::silent-answer-p text) is)
        ((getf leader :slot) eql 2))
      (is (nck::silent-answer-p (nck::board-answer-text host lane "mine" "250")) "a peer's wake in the task folds")
      (person-said host "300" "what is still open?")
      (is (equal "mine" (nck::board-answer-text host lane "mine" "300")) "the later question: each answers")
      (is (equal "mine" (nck::board-answer-text host lane "mine" nil)) "an ask with no place belongs to the newest task")
      (is (nck::silent-answer-p (nck::board-answer-text host lane "mine" "100")) "the first task's answers still fold")
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s2 · score 5/5 · all" :message "400")))
      (is (equal "mine" (nck::board-answer-text host lane "mine" "300")) "only the peer scored in the new task: this bot answers")
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 4/5 · most" :user "999" :name "self" :message "410")))
      (is (nck::silent-answer-p (nck::board-answer-text host lane "mine" "300")) "a losing result posted in the new task folds its answers")
      (is (nck::silent-answer-p (nck::board-answer-text host lane "mine" "100")) "and a late result still counts for the first"))))

(deftest channel-team-a-folded-answer-says-so-and-asks-no-final-answer ()
  ;; The kit folds an outscored answer, the bot never chose silence: its card
  ;; settles to one line naming the leader where a silent answer's card is
  ;; deleted, and it is never told it answered NO_REPLY and asked for a
  ;; final answer -- the wake it answered stays untaken.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host))
          (executor (nck::host-executor host)))
      (person-said host "100" "fix the sign-in")
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 3/5 · partial" :user "999" :name "self" :message "190")))
      (is (nck::note-board-post host (said-in-thread host "**SOLVED** s2 · score 5/5 · done" :message "200")))
      (setf (gethash (cons "test" "42") nck::*talk-wakes*)
            (list (cons "250" (said-in-thread host "<@999> agreed?" :message "250"))))
      (nck::deliver-answer host lane (nck:make-turn-digest :turn-id "turn-1" :phase :completed
                                                           :answer "mine" :ask-id "250" :status-id "card-1"))
      (let ((plans (nck:recording-executor-plans executor)))
        (is (notany (lambda (plan) (search "mine" (or (plan-content plan) ""))) plans) "the answer does not post")
        (is-present (fold (find-if (lambda (plan)
                                       (and (equal "PATCH" (nck:request-plan-method plan))
                                            (search "/card-1" (nck:request-plan-path plan))))
                                     plans)) "the card settles"
          (is (equal "Answer folded: s2 leads this task at 5/5, so its answer is the one posted"
                     (getf (plan-field fold "card") :headline))))
        (is (notany (lambda (plan) (equal "DELETE" (nck:request-plan-method plan))) plans) "nothing is deleted"))
      (is (assoc "250" (gethash (cons "test" "42") nck::*talk-wakes*) :test #'equal) "the wake stays untaken")
      (is (cdr (assoc "250" (gethash (cons "test" "42") nck::*talk-wakes*) :test #'equal)) "and unspent"))))

(deftest channel-team-a-result-names-the-scorer-it-was-measured-on ()
  ;; A scored post names its scorer by a key every kit computes alike -- the
  ;; first hex digits of the command's SHA-256 -- and a post from a kit that
  ;; names none still reads.
  (let ((key (nlk:short-digest "bash image/score.sh" 6)))
    (is (equal key (nck::scorer-key "  bash image/score.sh ")) "the key is the trimmed command's")
    (is (equal (list "SOLVED" 2 "84/84" "every image fits" key)
               (multiple-value-list
                (nck::parse-board-line (format nil "**SOLVED** s2 · score 84/84 · scorer ~a · every image fits" key)))))
    (is (equal (format nil "**FINDING** s1 · score 3/4 · scorer ~a · half" key)
               (nck::board-line "FINDING" 1 "half" :score "3/4" :scorer key)))
    (is (equal "bash image/score.sh" (nck::scorer-command "`bash image/score.sh` from a nodecode copy")))))

(defun steal-thread-board (host)
  "Post thread 42's board after an ask of two tasks, as HOST's kit hears it:
s2 and s3 post a scorer each, s1 solves the first, s2 the second, and s3
adopts both. => whether every post kept its slot."
  (let ((sign-in (nlk:short-digest "bash mcp/score.sh" 6))
        (images (nlk:short-digest "bash image/score.sh" 6)))
    (loop for (user name message text)
            in `(("777" "alpha" "100" "**SCORER** s2 · `bash mcp/score.sh` from a cells copy")
                 ("888" "beta" "110" "**SCORER** s3 · `bash image/score.sh` from a nodecode copy")
                 ("999" "gamma" "300" ,(format nil "**SOLVED** s1 · score 16/16 · scorer ~a · sign-in works" sign-in))
                 ("888" "beta" "310" ,(format nil "**ADOPT** s3 · score 16/16 · scorer ~a · reproduces" sign-in))
                 ("777" "alpha" "400" ,(format nil "**SOLVED** s2 · score 84/84 · scorer ~a · every image fits" images))
                 ("888" "beta" "410" ,(format nil "**ADOPT** s3 · score 84/84 · scorer ~a · reproduces" images)))
          always (nck::note-board-post host (said-in-thread host text :user user :name name :message message)))))

(defmacro with-steal-thread ((host self) &body body)
  "Run BODY with HOST the kit of SELF, one of the steal thread's three bots,
its board posted."
  `(with-team-thread (,host "42" :self ,self
                             :peers (remove ,self '(("999" . "gamma") ("777" . "alpha") ("888" . "beta"))
                                            :key #'car :test #'equal))
     (setf (gethash (cons "test" "42") nck::*thread-slots*) (list "999" "777" "888"))
     (is (steal-thread-board ,host) "every post keeps its slot")
     ,@body))

(deftest channel-team-each-scorer-is-its-own-race ()
  ;; An ask of two tasks gets two scorers, and a result ranks only against
  ;; results from its own: each task's best writes an answer, and a bot that
  ;; leads neither folds. On one scale, gamma's 16/16 on the first scorer
  ;; came first and folded both finished answers on the second.
  (with-steal-thread (host "777")
    (let ((text (nck::board-answer-text host (running-thread-lane host) "images done")))
      (is (equal "images done" text) "the second scorer's leader answers")))
  (with-steal-thread (host "999")
    (let ((text (nck::board-answer-text host (running-thread-lane host) "sign-in done")))
      (is (equal "sign-in done" text) "the first scorer's leader answers")))
  (with-steal-thread (host "888")
    (let ((text (nck::board-answer-text host (running-thread-lane host) "both reproduce")))
      (is (nck::silent-answer-p text) "a bot that leads neither folds"))
    (let ((nck::*hosts* (list host))
          (sign-in (nlk:short-digest "bash mcp/score.sh" 6))
          (images (nlk:short-digest "bash image/score.sh" 6)))
      (let ((standing (getf (nck:board-read "42" :platform "test") :standing)))
        (is (equal (list (format nil "s1 16/16 · scorer ~a" sign-in) (format nil "s3 16/16 · scorer ~a" sign-in)
                         (format nil "s2 84/84 · scorer ~a" images) (format nil "s3 84/84 · scorer ~a" images))
                   standing) "the board reads each scorer's standing")))))

(deftest channel-team-a-result-that-names-no-scorer-ranks-under-the-first ()
  ;; A kit from before results named their scorer posts them bare: they rank
  ;; under the board's first scorer, so a one-scorer thread still folds to
  ;; one answer while kits of both kinds share it.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host)))
      (is (nck::note-board-post host (said-in-thread host "**SCORER** s2 · `bash score.sh`" :message "100")))
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s2 · score 5/5 · bare" :message "200")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 1 :user "999" :score "5/5" :value 1
                                              :scorer (nlk:short-digest "bash score.sh" 6)
                                              :message "300" :at 1))
      (let ((text (nck::board-answer-text host lane "mine")))
        (is (nck::silent-answer-p text) "the bare 5/5 came first under the same scorer")))))

(deftest channel-team-a-verify-ranks-under-the-scorer-it-ran ()
  ;; A verify keeps the key of the scorer it ran -- the SCORER post whose
  ;; command it runs or wraps, else its own command's -- improves only
  ;; against that scorer's verifies, and the post after it names that key.
  (with-team-thread (host "42" :peers '(("777" . "alpha") ("888" . "beta")))
    (let ((lane (running-thread-lane host))
          (nck::*hosts* (list host))
          (sign-in (nlk:short-digest "echo 4/4" 6))
          (images (nlk:short-digest "echo 1/2" 6)))
      (is (nck::note-board-post host (said-in-thread host "**SCORER** s2 · `echo 4/4` the sign-in" :message "100")))
      (is (nck::note-board-post host (said-in-thread host "**SCORER** s3 · `echo 1/2` the images"
                                                     :user "888" :name "beta" :message "110")))
      (is (equal sign-in (getf (nck:board-verify "42" :platform "test") :scorer)) "the board's first scorer by default")
      (is (getf (nck:board-post "42" :solved "sign-in works" :platform "test") :posted))
      (is-present (run (nck:board-verify "42" :command "cd /tmp && echo 1/2" :platform "test")) "the second scorer ran, wrapped in a cd"
        (is (equal images (getf run :scorer)))
        (is (getf run :improved) "its first verify improves, whatever the first scorer measured")
        (is (equal "1/2" (getf run :best))))
      (let ((card (nck::board-card-line (nck:lane-session-id lane))))
        (is (equal "score 1/2" card) "the card ranks the newest among its own scorer's"))
      (is-present (post (nck:board-post "42" :finding "half the images fit" :platform "test")) "the finding posted"
        (is (equal (format nil "**FINDING** s1 · score 1/2 · scorer ~a · half the images fit" images) (getf post :line))))
      (is (equal "s1 1/2" (getf (nck:board-verify "42" :command "echo 1/2" :platform "test") :leader)) "its scorer's leader")
      (is (equal (nlk:short-digest "echo 2/2" 6) (getf (nck:board-verify "42" :command "echo 2/2" :platform "test") :scorer)) "a command no SCORER names is its own scorer"))))

(deftest channel-team-promote-keeps-a-best-branch-per-scorer ()
  ;; Each scorer's best commit has a branch of its own: a result on the
  ;; second scorer never competes with the first's.
  (with-temp-workspace (repo)
    (flet ((git (&rest args)
             (uiop:run-program (list* "git" "-C" (namestring repo) "-c" "user.name=t" "-c" "user.email=t@t" args)
                               :output :string)))
      (git "init" "-q")
      (git "commit" "-q" "--allow-empty" "-m" "one")
      (with-team-thread (host "42" :peers '(("777" . "alpha")))
        (let ((nck::*hosts* (list host)))
          (running-thread-lane host)
          (push (list :score "4/4" :value 1 :at 1 :scorer "aaaaaa") (gethash (cons "test" "42") nck::*board-scores*))
          (is (equal "board/42-aaaaaa" (getf (nck:board-promote "42" repo "HEAD" :platform "test") :branch)))
          (git "commit" "-q" "--allow-empty" "-m" "two")
          (push (list :score "1/2" :value 1/2 :at 2 :scorer "bbbbbb") (gethash (cons "test" "42") nck::*board-scores*))
          (is-present (promoted (nck:board-promote "42" repo "HEAD" :platform "test")) "the second scorer's result"
            (is (getf promoted :promoted) "promotes on its own branch")
            (is (equal "board/42-bbbbbb" (getf promoted :branch))))
          (is (equal (nlk:trimmed (git "rev-parse" "HEAD~1")) (nlk:trimmed (git "rev-parse" "board/42-aaaaaa"))) "the first scorer's best stays"))))))

(deftest channel-team-a-promoted-branch-reads-by-its-short-name ()
  ;; Git looks a short name up in its own directory before refs/heads, so a
  ;; score kept there under the branch's name was read as a broken ref: every
  ;; command naming the branch warned about it.
  (with-temp-workspace (repo)
    (flet ((git (&rest args)
             (nlk:trimmed
              (uiop:run-program (list* "git" "-C" (namestring repo) "-c" "user.name=t" "-c" "user.email=t@t" args)
                                :output :string :error-output :output))))
      (git "init" "-q")
      (git "commit" "-q" "--allow-empty" "-m" "one")
      (with-team-thread (host "42" :peers '(("777" . "alpha")))
        (let ((nck::*hosts* (list host)))
          (running-thread-lane host)
          (push (list :score "3/4" :value 3/4 :at 1 :scorer "aaaaaa") (gethash (cons "test" "42") nck::*board-scores*))
          (is-present (promoted (nck:board-promote "42" repo "HEAD" :platform "test")) "the result promoted"
            (is (getf promoted :promoted))
            (is (equal (git "rev-parse" "HEAD") (git "rev-parse" "--verify" (getf promoted :branch))) "the commit alone, and no warning")))))))

(deftest channel-team-a-deleted-board-branch-holds-no-score ()
  ;; A board's branch goes once it is merged, and the score kept for it goes
  ;; with it: a full score nothing holds beat every later result.
  (with-temp-workspace (repo)
    (flet ((git (&rest args)
             (nlk:trimmed
              (uiop:run-program (list* "git" "-C" (namestring repo) "-c" "user.name=t" "-c" "user.email=t@t" args)
                                :output :string :error-output :output)))
           (promotes-p (score value)
             (push (list :score score :value value :at 1 :scorer "aaaaaa")
                   (gethash (cons "test" "42") nck::*board-scores*))
             (getf (nck:board-promote "42" repo "HEAD" :platform "test") :promoted)))
      (git "init" "-q")
      (git "commit" "-q" "--allow-empty" "-m" "one")
      (with-team-thread (host "42" :peers '(("777" . "alpha")))
        (let ((nck::*hosts* (list host)))
          (running-thread-lane host)
          (is (promotes-p "4/4" 1) "the first result promotes")
          (git "branch" "-D" "board/42-aaaaaa")
          (git "commit" "-q" "--allow-empty" "-m" "two")
          (is (promotes-p "3/4" 3/4) "with the branch gone, any result is the first again")
          (is (equal (git "rev-parse" "HEAD") (git "rev-parse" "--verify" "refs/heads/board/42-aaaaaa")) "and the branch is back at it")
          (is (not (promotes-p "2/4" 1/2)) "the new branch's score is kept")
          (is (promotes-p "4/4" 1) "and only a better one beats it"))))))

(deftest channel-team-promote-carries-over-the-score-an-older-kit-kept ()
  ;; An older kit keeps the score at the branch's own name in the git
  ;; directory. Its score is the one the branch holds, whichever way it
  ;; compares with this kit's last, and it moves out of git's sight.
  (with-temp-workspace (repo)
    (flet ((git (&rest args)
             (nlk:trimmed
              (uiop:run-program (list* "git" "-C" (namestring repo) "-c" "user.name=t" "-c" "user.email=t@t" args)
                                :output :string :error-output :output)))
           (older-kit-keeps (line)
             (with-open-file (out (merge-pathnames ".git/board/42-aaaaaa" repo)
                                  :direction :output :if-exists :supersede)
               (write-line line out)))
           (promotes-p (score value)
             (push (list :score score :value value :at 1 :scorer "aaaaaa")
                   (gethash (cons "test" "42") nck::*board-scores*))
             (getf (nck:board-promote "42" repo "HEAD" :platform "test") :promoted)))
      (git "init" "-q")
      (git "commit" "-q" "--allow-empty" "-m" "one")
      (with-team-thread (host "42" :peers '(("777" . "alpha")))
        (let ((nck::*hosts* (list host)))
          (running-thread-lane host)
          (is (promotes-p "2/8" 1/4) "the first result promotes")
          (older-kit-keeps "0.75 6/8")
          (is (not (promotes-p "4/8" 1/2)) "a result under the older kit's does not")
          (is (equal (git "rev-parse" "HEAD") (git "rev-parse" "--verify" "board/42-aaaaaa")) "and git no longer sees the score")
          (is (not (promotes-p "5/8" 5/8)) "the score stays kept once it moved")
          (older-kit-keeps "0.125 1/8")
          (is (promotes-p "4/8" 1/2) "a result over the one the older kit left there does"))))))

(deftest channel-team-the-brief-names-the-slots-and-the-verbs ()
  ;; A lane in a team's thread is told its slot, its peers' and the verbs.
  (with-team-thread (host "42" :peers '(("777" . "alpha") ("888" . "beta")))
    (let ((where (nck::peers-where host (said-in-thread host "go" :user "u1" :bot nil) "Where you are.")))
      (is (search "You are s1; @alpha is s2, @beta is s3." where))
      (is (search "(nck:board-verify \"42\"" where))
      (is (search "(nck:board-post \"42\" :claim" where))
      (is (search "no single measurable task" where))
      (is (search "an ask of several tasks gets one SCORER each" where) "a scorer per task")
      (is (search "a result ranks only against results from its own scorer" where) "and a race per scorer")
      (is (search "is talked through here instead" where) "a question is a conversation, not three answers")
      (is (search "goes up as a reply to it" where))
      (is (search "goes up as a reply to it" (nck::peers-paragraph '(("777" . "alpha")))) "peers without a board talk the same way")
      (is (search "or reply to its message: either wakes it" where) "a reply wakes the peer it answers")
      (is (search "replies to a message of yours, is an ask and" (nck::peers-paragraph '(("777" . "alpha")))))
      (is (search "The talk ends in one final answer for the person" where) "a talk has an end")
      (is (search "The talk ends in one final answer for the person" (nck::peers-paragraph '(("777" . "alpha"))))))))

(deftest channel-team-verify-is-the-only-source-of-a-score ()
  ;; The scorer's last line is the score: kept as this bot's, put on its card,
  ;; and carried by its next scored post -- which no bot can type itself.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host))
          (nck::*hosts* (list host)))
      (is (signals-error error (nck:board-post "42" :finding "fixed it" :platform "test")) "no verify, no scored post")
      (is-present (run (nck:board-verify "42" :command "printf 'ok 1\\nscore: 3/4\\n'" :platform "test")) "the scorer ran"
        (is (equal "3/4" (getf run :score)))
        (is (getf run :improved))
        (is (not (getf run :solved))))
      (is (search "score 3/4" (nck::board-card-line (nck:lane-session-id lane))) "the card shows it")
      (is (signals-error error (nck:board-post "42" :solved "done" :platform "test")) "SOLVED takes the target")
      (is (getf (nck:board-verify "42" :command "echo 4/4" :platform "test") :solved))
      (is (signals-error error (nck:board-verify "42" :command "echo 9/9; sleep 5; echo score: 9/14" :timeout 1 :platform "test")) "a run the timeout cut scores nothing, whatever it printed first")
      (is-present (post (nck:board-post "42" :finding "the cache key missed the profile" :platform "test")) "the finding posted"
        (is (getf post :posted))
        (is (equal (format nil "**FINDING** s1 · score 4/4 · scorer ~a · the cache key missed the profile"
                           (nlk:short-digest "echo 4/4" 6))
                   (getf post :line))))
      (is (equal "4/4" (getf (first (nck::board-posts host "42")) :score)) "and the board keeps it"))))

(deftest channel-team-a-post-needs-no-turn-in-its-thread (with-temp-store ())
  ;; 2026-11-18: a cron job told to post a SCORER on a thread's board ran in
  ;; its own session after the reaper had let the thread's lane go, and the
  ;; post failed `no lane answers': the bot held its slot and the thread was
  ;; open. A post goes to the thread itself -- through a lane of the bot's
  ;; there, running or idle, else the thread's room -- from any turn, or none.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((nck::*hosts* (list host))
          (executor (nck::host-executor host)))
      (nlk:create-session :id "chat-100-t42")
      (is-present (post (nck:board-post "42" :claim "bisect the config loader" :platform "test")) "a post with no lane in the thread"
        (is (getf post :posted))
        (is (equal "**CLAIM** s1 · bisect the config loader" (getf post :line))))
      (is (equal "/rooms/42/messages" (nck:request-plan-path (first (last (recorded-plans executor))))) "posted in the thread")
      (is (equal "**CLAIM** s1 · the parser" (getf (nck:board-post "42" :claim "s1 · the parser" :platform "test") :line)) "a slot the words name already is named once")
      ;; A later image knows the slots only from the room's state.
      (nck::save-thread-slots host "42" "chat-100-t42")
      (remhash (cons "test" "42") nck::*thread-slots*)
      (is (getf (nck:board-post "42" :fail "the cache" :platform "test") :posted) "the slot the room keeps")
      (let ((lane (running-thread-lane host)))
        (setf (nck:lane-active-turn-id lane) nil)
        (is (getf (nck:board-post "42" :fail "the loader" :platform "test") :posted) "a lane there with no turn running"))
      (is (signals-error error (nck:board-post "43" :claim "elsewhere" :platform "test")) "a thread with no board of this bot's"))))

(deftest channel-team-verify-reads-the-score-from-stdout-alone ()
  ;; A scorer's stderr comes after its last line: an EXIT trap's complaint
  ;; naming a pid scored that pid once, and higher is better, so the bogus
  ;; best outranked every real run after it.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let* ((nck::*hosts* (list host))
           (lane (running-thread-lane host))
           (trapped "trap 'echo \"score.sh: line 28: /proc/2714128/environ: No such file or directory\" >&2' EXIT; echo 10/10"))
      (is-present (run (nck:board-verify "42" :command trapped :platform "test")) "the scorer ran"
        (is (equal "10/10" (getf run :score)) "the score is stdout's last line, not stderr's pid")
        (is (getf run :solved))
        (is (search "/proc/2714128/environ" (getf run :output)) "its stderr still shows"))
      (is (search "score 10/10" (nck::board-card-line (nck:lane-session-id lane))) "the card shows the score")
      (is (equal "10/10" (getf (nck:board-verify "42" :command trapped :platform "test") :best)) "the best stays a score")
      (is (signals-error error (nck:board-verify "42" :command "echo 10/10; echo wrote /tmp/run-2714128.log" :platform "test")) "a last line that is not a score scores nothing")
      (is (equal '("10/10" "10/10") (mapcar (lambda (e) (getf e :score)) (nck::board-scores host "42"))) "and nothing else was kept"))))

(deftest channel-team-promote-moves-the-best-branch-by-compare-and-swap ()
  ;; The best commit moves only for a better verified score.
  (with-temp-workspace (repo)
    (flet ((git (&rest args)
             (uiop:run-program (list* "git" "-C" (namestring repo) "-c" "user.name=t" "-c" "user.email=t@t" args)
                               :output :string)))
      (git "init" "-q")
      (git "commit" "-q" "--allow-empty" "-m" "one")
      (with-team-thread (host "42" :peers '(("777" . "alpha")))
        (let ((nck::*hosts* (list host)))
          (running-thread-lane host)
          (push (list :score "3/4" :value 3/4 :at 1) (gethash (cons "test" "42") nck::*board-scores*))
          (is (getf (nck:board-promote "42" repo "HEAD" :platform "test") :promoted) "the first result promotes")
          (git "commit" "-q" "--allow-empty" "-m" "two")
          (push (list :score "2/4" :value 1/2 :at 2) (gethash (cons "test" "42") nck::*board-scores*))
          (is (not (getf (nck:board-promote "42" repo "HEAD" :platform "test") :promoted)) "a worse one does not")
          (push (list :score "4/4" :value 1 :at 3) (gethash (cons "test" "42") nck::*board-scores*))
          (is (getf (nck:board-promote "42" repo "HEAD" :platform "test") :promoted) "a better one does")
          (is (equal (nlk:trimmed (git "rev-parse" "HEAD")) (nlk:trimmed (git "rev-parse" "board/42")))))))))

(deftest channel-team-only-a-nonzero-leader-on-the-same-scorer-folds ()
  ;; A bot with no posted score answers for itself (with its attached files),
  ;; even when a peer posted a result on the board; a score of zero (0.0, 0,
  ;; 0/N) never folds anything; and a losing result folds only under a
  ;; non-zero leader on a scorer this bot actually posted on.
  (with-team-thread (host "42" :self "999" :peers '(("777" . "alpha")))
    (setf (gethash (cons "test" "42") nck::*thread-slots*) (list "777" "999"))
    (let* ((lane (running-thread-lane host))
           (executor (nck::host-executor host))
           (nck::*hosts* (list host)))
      (write-pea-fixture)
      (person-said host "100" "run the A/B test and review the dataset")
      (is (nck::note-board-post host (said-in-thread host "**CLAIM** s1 · paired A/B" :user "777" :name "alpha" :message "110")))
      (is (nck::note-board-post host (said-in-thread host "**CLAIM** s2 · factual review" :user "999" :name "self" :message "120")))
      (is (nck::note-board-post host (said-in-thread host "**SCORER** s1 · `sh verify`" :user "777" :name "alpha" :message "130")))
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 0.0 · scorer a58c2b · zero verified" :user "777" :name "alpha" :message "140")))
      (nck:answer-file *pea-path* :platform "test" :thread "42")
      (nck::deliver-answer host lane (nck:make-turn-digest :turn-id "turn-1" :phase :completed
                                                           :answer "review ready" :ask-id "100" :status-id "card-1"))
      (let ((plans (nck:recording-executor-plans executor)))
        (is-present (posted (find-if (lambda (p) (search "review ready" (or (plan-content p) ""))) plans)) "unscored bot's answer posts"
          (is (equalp #("pea.png") (plan-field posted "files")) "and its attached file rides with it"))
        (is (notany (lambda (p) (search "Answer folded" (or (getf (plan-field p "card") :headline) ""))) plans) "never folded behind peer's 0.0"))
      ;; Even when a peer posts a non-zero score on a scorer this bot never ran, this bot answers.
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 4/5 · scorer bbb111 · non-zero" :user "777" :name "alpha" :message "150")))
      (is (equal "separate work" (nck::board-answer-text host lane "separate work" "100")) "unscored bot answers beside a peer's non-zero score")
      ;; Both post 0.0 on the same scorer: a score of zero never folds anything.
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 2 :user "999" :score "0.0" :value 0.0d0
                                              :scorer "a58c2b" :message "160" :at 160))
      (is (equal "my zero" (nck::board-answer-text host lane "my zero" "100")) "a peer's 0.0 on the same scorer never folds")
      ;; Same for 0/5 and 0 over a negative score.
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 0/5 · scorer ccc222 · none" :user "777" :name "alpha" :message "170")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 2 :user "999" :score "0/5" :value 0
                                              :scorer "ccc222" :message "180" :at 180))
      (is (equal "my 0/5" (nck::board-answer-text host lane "my 0/5" "100")) "a peer's 0/5 never folds")
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 0 · scorer ddd333 · zero" :user "777" :name "alpha" :message "190")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 2 :user "999" :score "-1" :value -1
                                              :scorer "ddd333" :message "200" :at 200))
      (is (equal "my -1" (nck::board-answer-text host lane "my -1" "100")) "a peer's 0 never folds even over a negative score")))
  ;; Posting a losing score on a scorer with a non-zero peer leader folds under THAT scorer's leader.
  (with-team-thread (host "42" :self "888" :peers '(("999" . "gamma") ("777" . "alpha")))
    (setf (gethash (cons "test" "42") nck::*thread-slots*) (list "999" "777" "888"))
    (let ((lane (running-thread-lane host)))
      (is (nck::note-board-post host (said-in-thread host "**SOLVED** s1 · score 16/16 · scorer aaa111 · first" :user "999" :name "gamma" :message "100")))
      (is (nck::note-board-post host (said-in-thread host "**SOLVED** s2 · score 84/84 · scorer bbb222 · second" :user "777" :name "alpha" :message "110")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 3 :user "888" :score "0/84" :value 0
                                              :scorer "bbb222" :message "120" :at 120))
      (is-values (text leader) (nck::board-answer-text host lane "mine")
        ((nck::silent-answer-p text) is)
        ((getf leader :slot) eql 2)
        ((equal "84/84" (getf leader :score)) is))
      ;; If this bot also posted 0.0 on a third scorer led at 0.0, it does not fold.
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s1 · score 0.0 · scorer eee555 · zero" :user "999" :name "gamma" :message "130")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 3 :user "888" :score "0.0" :value 0.0d0
                                              :scorer "eee555" :message "140" :at 140))
      (is (equal "mine" (nck::board-answer-text host lane "mine")) "a zero-led scorer this bot entered prevents folding")))
  ;; Negated latency/size scores (non-zero negatives) still fold a same-scorer loser.
  (with-team-thread (host "42" :peers '(("777" . "alpha")))
    (let ((lane (running-thread-lane host)))
      (is (nck::note-board-post host (said-in-thread host "**FINDING** s2 · score -100 · scorer fff666 · faster" :user "777" :name "alpha" :message "100")))
      (nck::record-board-post host "42" (list :kind "FINDING" :slot 1 :user "999" :score "-150" :value -150
                                              :scorer "fff666" :message "110" :at 110))
      (is-values (text leader) (nck::board-answer-text host lane "mine")
        ((nck::silent-answer-p text) is)
        ((getf leader :slot) eql 2)
        ((equal "-100" (getf leader :score)) is)))))
