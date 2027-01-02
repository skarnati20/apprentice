;;;; chat.lisp

(in-package :apprentice)


(defvar *chat-thread* nil)
(defvar *tui-chat-lock*
  (bt:make-lock "tui-chat-lock"))
(defvar *chat-processing* nil)
(defvar *message-queue* nil)


(defstruct queued-chat-job
  prompt
  display
  items
  on-token
  on-tool-call
  on-turn
  on-completion)

(defstruct chat-session
  (id :output-1)
  (conversation nil)
  (thread nil)
  (lock (bt:make-lock "tui-chat-session-lock"))
  (processing nil)
  (queue nil)
  (active-process nil)
  (generation 0)
  (live-token-history nil))


(defun session-conversation (session)
  (or (chat-session-conversation session)
      (setf (chat-session-conversation session) (make-conversation))))

(defun session-generation-current-p (session gen)
  (and (chat-session-p session)
       (bt:with-lock-held ((chat-session-lock session))
         (= gen (chat-session-generation session)))))

(defun chat-session-busy-p (session)
  "Return T when SESSION is currently processing a turn or has queued messages."
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (or (chat-session-processing session)
          (not (null (chat-session-queue session)))
          (not (null (chat-session-active-process session)))))))

(defun chat-session-has-queued-p (session)
  "Return T when SESSION has one or more queued messages waiting to run."
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (not (null (chat-session-queue session))))))

(defun pop-last-queued-job (session)
  "Remove and return the most recently queued QUEUED-CHAT-JOB from SESSION, or NIL."
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (let ((q (chat-session-queue session)))
        (when q
          (let ((last-job (car (last q))))
            (setf (chat-session-queue session) (butlast q))
            last-job))))))

(defun set-session-live-token-history (session msgs)
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (setf (chat-session-live-token-history session) msgs))))

(defun clear-session-live-token-history (session)
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (setf (chat-session-live-token-history session) nil))))

(defun interrupt-chat-session (session)
  "Interrupt SESSION's currently running generation/stream (without touching other sessions).
   Returns T if an active run was interrupted, or NIL if idle."
  (when (chat-session-p session)
    (let ((th nil)
          (proc nil)
          (was-active nil))
      (bt:with-lock-held ((chat-session-lock session))
        (setf was-active (or (chat-session-processing session)
                             (not (null (chat-session-active-process session)))
                             (and (chat-session-thread session)
                                  (bt:thread-alive-p (chat-session-thread session)))))
        (when was-active
          (incf (chat-session-generation session))
          (setf proc (chat-session-active-process session)
                th (chat-session-thread session)
                (chat-session-active-process session) nil
                (chat-session-processing session) nil
                (chat-session-queue session) nil
                (chat-session-live-token-history session) nil
                (chat-session-thread session) nil)))
      (when proc
        (terminate-stream-process proc))
      (when (and th (bt:thread-alive-p th))
        (ignore-errors (bt:destroy-thread th)))
      was-active)))

(defun stop-chat-session (session)
  (when (chat-session-p session)
    (let ((th nil)
          (proc nil))
      (bt:with-lock-held ((chat-session-lock session))
        (incf (chat-session-generation session))
        (setf (chat-session-queue session) nil
              (chat-session-processing session) nil
              (chat-session-live-token-history session) nil
              proc (chat-session-active-process session)
              (chat-session-active-process session) nil
              th (chat-session-thread session)
              (chat-session-thread session) nil))
      (when proc
        (terminate-stream-process proc))
      (when (and th (bt:thread-alive-p th))
        (ignore-errors (bt:destroy-thread th))))))


(defun tui-chat (prompt &key conversation on-token on-tool-call on-turn on-completion should-commit-fn)
  (declare (ignore on-completion))
  (let ((loop-fn (resolve-loop *loop*))
        (convo (or conversation (ensure-conversation))))
    (if loop-fn
        (progn
          (when (not *allowed-dirs*)
            (format t "Warning: No allowed dirs set. Use `add-allowed-dir` for proper tool use~%"))
          (handler-case
              (when *anchor-dir*
                (process-dir *anchors* *anchor-dir*))
            (error () "Unable to process anchors"))
          (destructuring-bind (content msgs)
              (apply loop-fn prompt
                     :history (conversation-chat-history convo)
                     :on-tool-call on-tool-call
                     :on-token on-token
                     :on-turn on-turn
                     (unwrap-options *options*))
            (when (or (null should-commit-fn) (funcall should-commit-fn))
              (setf (conversation-chat-history convo) msgs)
              (when (and (boundp '*conversation*) (eq convo *conversation*))
                (setf *chat-history* msgs)))
            content))
        (error "Unknown loop: ~a" *loop*))))


(defun start-session-worker-thread (session)
  (bt:with-lock-held ((chat-session-lock session))
    (unless (and (chat-session-thread session)
                 (bt:thread-alive-p (chat-session-thread session)))
      (setf (chat-session-thread session)
            (bt:make-thread
             (lambda ()
               (loop
                 (let ((job nil)
                       (gen 0))
                   (bt:with-lock-held ((chat-session-lock session))
                     (if (chat-session-queue session)
                         (setf job (pop (chat-session-queue session))
                               gen (chat-session-generation session)
                               (chat-session-processing session) t)
                         (progn
                           (setf (chat-session-processing session) nil
                                 (chat-session-active-process session) nil
                                 (chat-session-thread session) nil)
                           (return))))
                   (let* ((next-prompt (queued-chat-job-prompt job))
                          (raw-on-token (queued-chat-job-on-token job))
                          (raw-on-tool-call (queued-chat-job-on-tool-call job))
                          (raw-on-turn (queued-chat-job-on-turn job))
                          (raw-on-completion (queued-chat-job-on-completion job))
                          (convo (session-conversation session))
                          (stdout-capture (make-string-output-stream))
                          (on-token (when raw-on-token
                                      (lambda (chunk)
                                        (when (session-generation-current-p session gen)
                                          (funcall raw-on-token chunk)))))
                          (on-tool-call (when raw-on-tool-call
                                          (lambda (name args result)
                                            (when (session-generation-current-p session gen)
                                              (funcall raw-on-tool-call name args result)))))
                          (on-turn (when raw-on-turn
                                     (lambda (turn msgs)
                                       (when (session-generation-current-p session gen)
                                         (funcall raw-on-turn turn msgs)))))
                          (*on-stream-process-fn*
                            (lambda (proc)
                              (let ((cancelled nil))
                                (bt:with-lock-held ((chat-session-lock session))
                                  (if (= gen (chat-session-generation session))
                                      (setf (chat-session-active-process session) proc)
                                      (setf cancelled t)))
                                (when (and cancelled proc)
                                  (terminate-stream-process proc)))))
                          (reply (handler-case
                                     (let ((*standard-output* stdout-capture)
                                           (*error-output* stdout-capture))
                                       (tui-chat next-prompt
                                                 :conversation convo
                                                 :on-token on-token
                                                 :on-tool-call on-tool-call
                                                 :on-turn on-turn
                                                 :on-completion raw-on-completion
                                                 :should-commit-fn (lambda ()
                                                                     (session-generation-current-p session gen))))
                                   (error (c)
                                     (format nil "Error: ~a" c))))
                          (warnings (string-trim '(#\Space #\Tab #\Newline)
                                                 (get-output-stream-string stdout-capture)))
                          (final-reply (if (plusp (length warnings))
                                           (format nil "*~a*~%~%~a" warnings (or reply ""))
                                           (or reply ""))))
                     (when (and raw-on-completion
                                (session-generation-current-p session gen))
                       (ignore-errors (funcall raw-on-completion final-reply)))))))
             :name (format nil "tui-chat-worker-~a" (chat-session-id session)))))))


(defun enqueue-session-chat-message (session prompt &key display items on-token on-tool-call on-turn on-completion)
  (let ((job (make-queued-chat-job :prompt prompt
                                   :display (or display prompt)
                                   :items items
                                   :on-token on-token
                                   :on-tool-call on-tool-call
                                   :on-turn on-turn
                                   :on-completion on-completion)))
    (bt:with-lock-held ((chat-session-lock session))
      (setf (chat-session-queue session)
            (append (chat-session-queue session) (list job)))))
  (start-session-worker-thread session))


(defun start-worker-thread (&key on-token on-tool-call on-turn on-completion)
  (unless (and *chat-thread* (bt:thread-alive-p *chat-thread*))
    (setf *chat-thread*
          (bt:make-thread
           (lambda ()
             (loop
               (let ((next-prompt nil))
                 (bt:with-lock-held (*tui-chat-lock*)
                   (if *message-queue*
                       (progn
                         (setf next-prompt (pop *message-queue*))
                         (setf *chat-processing* t))
                       (progn
                         (setf *chat-processing* nil)
                         (return))))
                 (let* ((stdout-capture (make-string-output-stream))
                        (reply (handler-case
                                   (let ((*standard-output* stdout-capture)
                                         (*error-output* stdout-capture))
                                     (tui-chat next-prompt
                                               :on-token on-token
                                               :on-tool-call on-tool-call
                                               :on-turn on-turn
                                               :on-completion on-completion))
                                 (error (c)
                                   (format nil "Error: ~a" c))))
                        (warnings (string-trim '(#\Space #\Tab #\Newline)
                                               (get-output-stream-string stdout-capture)))
                        (final-reply (if (plusp (length warnings))
                                         (format nil "*~a*~%~%~a" warnings (or reply ""))
                                         (or reply ""))))
                   (when on-completion
                     (ignore-errors (funcall on-completion final-reply)))))))
           :name "tui-chat-worker"))))


(defun enqueue-chat-message (prompt &key session display items on-token on-tool-call on-turn on-completion)
  (if (chat-session-p session)
      (enqueue-session-chat-message session prompt
                                    :display display
                                    :items items
                                    :on-token on-token
                                    :on-tool-call on-tool-call
                                    :on-turn on-turn
                                    :on-completion on-completion)
      (progn
        (bt:with-lock-held (*tui-chat-lock*)
          (setf *message-queue* (append *message-queue* (list prompt))))
        (start-worker-thread :on-token on-token
                             :on-tool-call on-tool-call
                             :on-turn on-turn
                             :on-completion on-completion))))
