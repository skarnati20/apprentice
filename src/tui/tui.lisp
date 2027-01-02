;;;; tui.lisp

(in-package :apprentice)


(declaim (ftype function
                dispatch-command
                create-input-modal
                create-output-modal
                create-status-modal
                add-modal-output
                add-modal-prompt
                append-modal-stream-token
                add-modal-tool-call
                commit-modal-reply
                clear-active-reply-lines
                output-modal-active-reply-p
                remove-last-queued-line
                interrupt-output-modal-reply
                input-restore-queued-job
                refresh-status-modal
                set-live-token-history
                clear-live-token-history))


;;;; TUI Runtime State


(defvar *tui-redraw-lock* (bt:make-lock "tui-redraw-lock"))
(defvar *tui-needs-redraw* nil)

(defun request-tui-redraw ()
  (bt:with-lock-held (*tui-redraw-lock*)
    (setf *tui-needs-redraw* t)))

(defun consume-tui-redraw ()
  (bt:with-lock-held (*tui-redraw-lock*)
    (prog1 *tui-needs-redraw*
      (setf *tui-needs-redraw* nil))))


;;;; Global Keymap


(defun set-global-keymap ()
  "Populate *GLOBAL-KEYMAP* with workspace bindings shared by Input and Output modals."
  (setf (crt:bindings *global-keymap*) nil
        *global-keybind-docs* nil)
  (add-global-binding (code-char 14)
                      (lambda (&rest args)
                        (declare (ignore args))
                        (throw 'modal-action :new-output-window))
                      "Create new output window")
  (add-global-binding (code-char 23)
                      (lambda (&rest args)
                        (declare (ignore args))
                        (throw 'modal-action :cycle-layout))
                      "Cycle window layout configuration")
  (add-global-binding (list (code-char 24) #\o)
                      (lambda (&rest args)
                        (declare (ignore args))
                        (throw 'modal-action :switch-modal))
                      "Switch focus to next modal"))

(set-global-keymap)


;;;; Terminal & Key Handling


(defparameter *pending-keymap* nil)

(defun key-named-p (key name)
  (or (eq key name)
      (and (crt:key-p key)
           (eq (crt:key-name key) name))))

(defun resize-key-p (key)
  (key-named-p key :resize))

(defun read-wide-event-safely (win)
  "Read a single wide event from WIN, safely dropping stray ncurses KEY_MOUSE events
   without invoking Croatoan's get-mouse-event (which can error or overflow on macOS)."
  (multiple-value-bind (ch fk) (crt::get-wide-char win)
    (cond
      ((= ch 0)
       (make-instance 'crt:event :key nil :code 0))
      ((and fk (= ch #o631)) ; KEY_MOUSE (409)
       (make-instance 'crt:event :key nil :code ch))
      (fk
       (crt::get-key-event ch))
      (t
       (make-instance 'crt:event :key (code-char ch) :code ch)))))

(defun enable-bracketed-paste ()
  "Enable terminal bracketed paste mode and register :paste-start / :paste-end keys."
  (ignore-errors
    (crt:define-function-key (crt:make-key :name :paste-start)
                             (format nil "~c[200~~" #\Escape))
    (crt:define-function-key (crt:make-key :name :paste-end)
                             (format nil "~c[201~~" #\Escape)))
  (ignore-errors
    (format *standard-output* "~c[?2004h" #\Escape)
    (finish-output *standard-output*)))

(defun disable-bracketed-paste ()
  "Disable terminal bracketed paste mode on TUI exit."
  (ignore-errors
    (format *standard-output* "~c[?2004l" #\Escape)
    (finish-output *standard-output*)))

(defun enable-sgr-mouse ()
  "Enable terminal SGR button-event mouse tracking (clicks, drags, wheel) and register :sgr-mouse."
  (ignore-errors
    (crt:define-function-key (crt:make-key :name :sgr-mouse)
                             (format nil "~c[<" #\Escape)))
  (ignore-errors
    (format *standard-output* "~c[?1002h~c[?1006h" #\Escape #\Escape)
    (finish-output *standard-output*)))

(defun disable-sgr-mouse ()
  "Disable terminal SGR mouse tracking on TUI exit."
  (ignore-errors
    (format *standard-output* "~c[?1006l~c[?1002l~c[?1000l" #\Escape #\Escape #\Escape)
    (finish-output *standard-output*)))

(defun parse-sgr-mouse-key-name (cb press-p)
  "Map SGR mouse button code CB and PRESS-P flag to a key name keyword, or NIL to ignore."
  (let ((btn (logand cb #x43)) ; bits 0, 1, and 6 (64 for scroll wheel)
        (drag-p (logtest cb 32)))
    (cond
      ((and (not press-p) (not drag-p) (= btn 0))
       :button-1-release)
      ((and press-p drag-p (= btn 0))
       :button-1-drag)
      ((and press-p (not drag-p))
       (case btn
         (0  :button-1-press)
         (1  :button-2-press)
         (2  :button-3-press)
         (64 :wheel-up)
         (65 :wheel-down)
         (otherwise nil)))
      (t nil))))

(defun read-sgr-mouse-event (win)
  "Read an SGR mouse sequence (<cb>;<cx>;<cy><M|m>) from WIN after ESC [ < has been consumed.
   Returns a CRT:MOUSE-EVENT instance, or NIL if malformed or ignored."
  (let ((nums (list 0 0 0))
        (idx 0)
        (has-digit nil)
        (final nil))
    (loop repeat 32
          do (multiple-value-bind (ch fk) (crt::get-wide-char win)
               (when (or fk (= ch 0))
                 (return))
               (let ((c (code-char ch)))
                 (cond
                   ((and (char<= #\0 c) (char<= c #\9))
                    (setf (nth idx nums) (+ (* (nth idx nums) 10)
                                            (- ch (char-code #\0)))
                          has-digit t))
                   ((and (char= c #\;) has-digit (< idx 2))
                    (incf idx)
                    (setf has-digit nil))
                   ((or (char= c #\M) (char= c #\m))
                    (when (and (= idx 2) has-digit)
                      (setf final c))
                    (return))
                   (t
                    (return))))))
    (when final
      (destructuring-bind (cb cx cy) nums
        (let ((name (parse-sgr-mouse-key-name cb (char= final #\M))))
          (when name
            (make-instance 'crt:mouse-event
                           :key (crt:make-key :name name
                                              :shift (logtest cb 4)
                                              :alt   (logtest cb 8)
                                              :ctrl  (logtest cb 16))
                           :code 0
                           :y (max 0 (1- cy))
                           :x (max 0 (1- cx)))))))))

(defun read-bracketed-paste (win)
  "Read characters from WIN until :paste-end arrives, normalizing CR/CRLF to LF."
  (let ((raw
          (with-output-to-string (out)
            (let ((orig-blocking (ignore-errors (crt:input-blocking win))))
              (unwind-protect
                  (progn
                    (ignore-errors (setf (crt:input-blocking win) t))
                    (loop for ev = (read-wide-event-safely win)
                          for k = (and ev (if (typep ev 'crt:event) (crt:event-key ev) ev))
                          while k
                          until (key-named-p k :paste-end)
                          do (cond
                               ((key-named-p k :sgr-mouse)
                                (read-sgr-mouse-event win))
                               ((characterp k)
                                (when (or (char= k #\Return)
                                          (char= k #\Newline)
                                          (char= k #\Tab)
                                          (graphic-char-p k))
                                  (write-char k out)))
                               ((or (key-named-p k :enter) (key-named-p k :return))
                                (write-char #\Newline out)))))
                (ignore-errors
                  (setf (crt:input-blocking win) (or orig-blocking *tui-poll-interval-ms*))))))))
    (normalize-newlines raw)))

(defun configure-escdelay (&optional (ms 25))
  "Lower ncurses ESCDELAY from 1000ms so bare Escape responds immediately while preserving CSI sequences."
  (ignore-errors
    (when (cffi:foreign-symbol-pointer "set_escdelay")
      (cffi:foreign-funcall "set_escdelay" :int ms :int))))

(defun find-handler-for-key (keymap key)
  (let* ((target-map (or *pending-keymap* keymap))
         (key-spec (cond
                     ((keywordp key) (crt:make-key :name key))
                     ((and (characterp key) (char= key #\Escape))
                      (crt:make-key :name :escape))
                     (t key)))
         (handler (or (crt::get-event-handler target-map key-spec)
                      (and (characterp key)
                           (crt::get-event-handler target-map key)))))
    (cond
      ((typep handler 'crt:keymap)
       (setf *pending-keymap* handler)
       :prefix)
      (handler
       (setf *pending-keymap* nil)
       handler)
      (t
       (setf *pending-keymap* nil)
       nil))))


;;;; Chat & Slash-Command Controller


(defun trim-input (input)
  (string-trim '(#\Space #\Tab #\Newline #\Return) input))

(defun slash-command-p (input)
  (and (plusp (length input))
       (char= (char input 0) #\/)))

(defun eval-slash-function (line modals)
  (let* ((line-split (remove "" (uiop:split-string (trim-input line) :separator " ")
                             :test #'string=))
         (cmd-name (first line-split))
         (args (cdr line-split))
         (result nil)
         (output (with-output-to-string (*standard-output*)
                   (setf result (apply #'dispatch-command cmd-name modals args)))))
    (cond
      ((plusp (length output)) output)
      (result (format nil "~a" result))
      (t nil))))

(defun on-completion (reply &optional modals output-id)
  (clear-live-token-history output-id)
  (commit-modal-reply reply (or modals *active-modals*) :output-id output-id)
  (refresh-status-modal (or modals *active-modals*)))

(defun stop-current-processing (&optional modals)
  (bt:with-lock-held (*tui-chat-lock*)
    (setf *message-queue* nil
          *chat-processing* nil))
  (dolist (sess (workspace-all-sessions))
    (stop-chat-session sess))
  (close-active-stream)
  (clear-live-token-history)
  (when (and *chat-thread* (bt:thread-alive-p *chat-thread*))
    (ignore-errors (bt:destroy-thread *chat-thread*)))
  (setf *chat-thread* nil)
  (let ((targets (or modals *active-modals*)))
    (when (listp targets)
      (dolist (m targets)
        (when (output-modal-p m)
          (clear-active-reply-lines m)))))
  (request-tui-redraw))

(defun handle-escape-interrupt (modals &key focus-input-on-recall)
  "Handle Escape in workspace modals:
   1. If the active output session has queued messages, pop the most recent one
      back into the Input modal (and focus Input if FOCUS-INPUT-ON-RECALL is true).
   2. Otherwise, if the active output session is processing/streaming, interrupt it."
  (let* ((target-id (workspace-active-output-id))
         (sess (and target-id (workspace-session-for target-id))))
    (cond
      ((and sess (chat-session-has-queued-p sess))
       (let ((job (pop-last-queued-job sess)))
         (when job
           (remove-last-queued-line modals :output-id target-id)
           (let ((in-modal (find-modal :input modals)))
             (when in-modal
               (input-restore-queued-job in-modal job)))
           (request-tui-redraw)
           (when focus-input-on-recall
             (throw 'modal-action (list :focus-modal :input)))
           t)))
      ((or (and sess (chat-session-busy-p sess))
           (output-modal-active-reply-p modals :output-id target-id))
       (when sess
         (interrupt-chat-session sess))
       (interrupt-output-modal-reply modals :output-id target-id)
       (clear-live-token-history target-id)
       (refresh-status-modal modals)
       t)
      (t nil))))

(defun handle-input (input modals &optional display-text items)
  (let ((trimmed (trim-input input))
        (disp (trim-input (or display-text input)))
        (target-id (workspace-active-output-id)))
    (when (plusp (length trimmed))
      (if (slash-command-p trimmed)
          (let ((res (eval-slash-function trimmed modals)))
            (sync-active-session-conversation)
            (add-modal-prompt disp modals :output-id target-id :thinking nil)
            (when (and res (not (string= res "")))
              (add-modal-output (format nil "~a" res) modals :output-id target-id))
            (refresh-status-modal modals))
          ;; Normal chat input: display compact pill text in target Output, send full expanded text to model
          (let* ((sess (and target-id (workspace-session-for target-id)))
                 (busy (and sess (chat-session-busy-p sess))))
            (add-modal-prompt disp modals :output-id target-id :busy busy)
            (enqueue-chat-message trimmed
                                  :session sess
                                  :display disp
                                  :items items
                                  :on-token (lambda (chunk)
                                              (append-modal-stream-token chunk nil :output-id target-id))
                                  :on-tool-call (lambda (name args result)
                                                  (add-modal-tool-call name args result nil :output-id target-id))
                                  :on-turn (lambda (turn msgs)
                                             (declare (ignore turn))
                                             (set-live-token-history msgs target-id)
                                             (when (or (null target-id)
                                                       (eq target-id (workspace-active-output-id)))
                                               (request-tui-redraw)))
                                  :on-completion (lambda (reply)
                                                   (on-completion reply nil target-id))))))))


;;;; Event Dispatch & Main Loop


(defun dispatch-mouse-event (mev active modals)
  "Dispatch a parsed CRT:MOUSE-EVENT MEV to the appropriate modal handler."
  (if (null mev)
      (values nil nil)
      (let* ((mkey (crt:event-key mev))
             (wheel-p (or (key-named-p mkey :wheel-up)
                          (key-named-p mkey :wheel-down)))
             (hovered (and wheel-p
                           (modal-click-switch-p active)
                           (find-modal-at modals
                                          (crt:position-y mev)
                                          (crt:position-x mev))))
             (hovered-handler (and hovered
                                   (not (eq hovered active))
                                   (find-handler-for-key (modal-keymap hovered) mkey))))
        (if (and hovered-handler (not (eq hovered-handler :prefix)))
            (values (funcall hovered-handler hovered modals mev) t)
            (let ((handler (find-handler-for-key (modal-keymap active) mkey)))
              (cond
                ((eq handler :prefix)
                 (values nil nil))
                (handler
                 (values (funcall handler active modals mev) t))
                (t
                 (values nil nil))))))))

(defun dispatch-event (scr active modals)
  "Poll for a single input event on ACTIVE's window and dispatch it.
   Returns (values action handled-p) where HANDLED-P is T when an event was processed."
  (let* ((win (modal-window active))
         (target-win (if (and win (open-stream-p win)) win scr)))
    (unless (numberp (crt:input-blocking target-win))
      (setf (crt:input-blocking target-win) *tui-poll-interval-ms*))
    (let* ((ev (read-wide-event-safely target-win))
           (key (and ev (if (typep ev 'crt:event) (crt:event-key ev) ev))))
      (if (null key)
          (values nil nil)
          (cond
            ((resize-key-p key)
             (resize-modals scr modals)
             (values nil t))
            ((key-named-p key :sgr-mouse)
             (dispatch-mouse-event (read-sgr-mouse-event target-win) active modals))
            ((key-named-p key :paste-start)
             (let ((pasted (read-bracketed-paste target-win))
                   (paste-fn (modal-on-paste-fn active)))
               (when (and paste-fn (plusp (length pasted)))
                 (funcall paste-fn active pasted)))
             (values nil t))
            (t
             (let ((handler (find-handler-for-key (modal-keymap active) key)))
               (cond
                 ((eq handler :prefix)
                  (values nil nil))
                 (handler
                  (values (funcall handler active modals ev) t))
                 ((and (modal-on-char-fn active)
                       (characterp key)
                       (graphic-char-p key))
                  (funcall (modal-on-char-fn active) active key)
                  (values nil t))
                 (t
                  (values nil nil))))))))))

(defun run-loop (scr modals &key action-handler on-exit)
  "Run the generic TUI event loop over MODALS.
   ACTION-HANDLER, if supplied, is called as (ACTION SCR MODALS) for non-core
   actions and returns (values new-modals handled-p).
   ON-EXIT, if supplied, is called as (MODALS) during teardown before closing modals."
  (setf *active-modals* modals)
  (consume-tui-redraw)
  (unwind-protect
       (catch 'tui-exit
         (handler-case
             (progn
               (redraw-modals scr modals)
               (loop
                 (let ((active (current-modal modals)))
                   (unless active (return))
                   (multiple-value-bind (action handled-p)
                       (catch 'modal-action
                         (dispatch-event scr active modals))
                     (cond
                       ((eq action :exit)
                        (return))
                       ((eq action :switch-modal)
                        (setf modals (cycle-modal modals)))
                       ((and (consp action) (eq (car action) :push-modal))
                        (let ((new-modal (funcall (second action) scr modals)))
                          (when new-modal
                            (if (find-modal (modal-id new-modal) modals)
                                (when (modal-window new-modal)
                                  (ignore-errors (close (modal-window new-modal))))
                                (setf modals (push-modal new-modal modals))))))
                       ((and action action-handler)
                        (multiple-value-bind (next-modals custom-handled-p)
                            (funcall action-handler action scr modals)
                          (cond
                            (custom-handled-p
                             (setf modals next-modals))
                            ((and (consp action) (eq (car action) :focus-modal))
                             (setf modals (switch-modal-to (second action) modals)))
                            ((and (consp action) (modal-p (car action)))
                             (setf modals action)))))
                       ((and (consp action) (eq (car action) :focus-modal))
                        (setf modals (switch-modal-to (second action) modals)))
                       ((and (consp action) (modal-p (car action)))
                        (setf modals action))
                       (t nil))
                     (setf *active-modals* modals)
                     (let ((needs-redraw (consume-tui-redraw)))
                       (when (or action handled-p needs-redraw)
                         (redraw-modals scr modals)))))))
           #+sbcl (sb-sys:interactive-interrupt () nil)))
    (setf *active-modals* nil)
    (consume-tui-redraw)
    (when (and scr (fboundp 'crt:cursor-visible-p))
      (ignore-errors (setf (crt:cursor-visible-p scr) t)))
    (disable-sgr-mouse)
    (disable-bracketed-paste)
    (ignore-errors (crt:set-mouse-event nil))
    (when on-exit
      (funcall on-exit modals))
    (close-modals modals)))

(defun run-tui (init-fn &key action-handler on-exit)
  "Initialize curses screen, build initial modals via (INIT-FN SCR), and run the event loop."
  (crt:with-screen (scr :input-echoing nil
                        :cursor-visible t
                        :enable-colors t)
    (configure-escdelay)
    (ignore-errors (crt:set-mouse-event nil))
    (enable-bracketed-paste)
    (enable-sgr-mouse)
    (run-loop scr (funcall init-fn scr)
              :action-handler action-handler
              :on-exit on-exit)))


;;;; Main Entrypoint


(defun init-modals (scr)
  "Create the default Apprentice TUI modals (:input, :output-1, :status)."
  (let* ((sh (max 1 (or (crt:height scr) 1)))
         (sw (max 1 (or (crt:width scr) 1)))
         (ws (reset-workspace))
         (first-id (make-output-modal-id 1)))
    (setf (tui-workspace-output-ids ws) (list first-id)
          (tui-workspace-active-output-id ws) first-id
          (tui-workspace-next-output-num ws) 2)
    (workspace-session-for first-id :initial-conversation (ensure-conversation))
    (multiple-value-bind (out-geom in-geom status-geom) (compute-layout sh sw)
      (destructuring-bind (out-y out-x out-h out-w) out-geom
        (destructuring-bind (in-y in-x in-h in-w) in-geom
          (destructuring-bind (st-y st-x st-h st-w) status-geom
            (let* ((out-modal (create-output-modal out-h out-w out-y out-x first-id))
                   (in-modal (create-input-modal in-h in-w :y in-y :x in-x :on-submit #'handle-input))
                   (status-modal (create-status-modal st-h st-w st-y st-x)))
              (setf (gethash first-id (tui-workspace-input-states ws))
                    (modal-data in-modal))
              (list in-modal out-modal status-modal))))))))

(defun start-tui ()
  (unless (uiop:getenv "TERM")
    (setf (uiop:getenv "TERM") "xterm-256color"))
  (load-global-config :silent t)
  (run-tui #'init-modals
           :action-handler #'handle-workspace-action
           :on-exit #'stop-current-processing))
