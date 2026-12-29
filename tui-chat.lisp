;;;; tui-chat.lisp

(in-package :apprentice)


(defvar *chat-thread* nil)
(defvar *tui-chat-lock*
  (bt:make-lock "tui-chat-lock"))
(defvar *chat-processing* nil)
(defvar *message-queue* nil)


(defstruct chat-session
  (id :output-1)
  (conversation nil)
  (thread nil)
  (lock (bt:make-lock "tui-chat-session-lock"))
  (processing nil)
  (queue nil)
  (live-token-history nil))


(defun session-conversation (session)
  (or (chat-session-conversation session)
      (setf (chat-session-conversation session) (make-conversation))))

(defun set-session-live-token-history (session msgs)
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (setf (chat-session-live-token-history session) msgs))))

(defun clear-session-live-token-history (session)
  (when (chat-session-p session)
    (bt:with-lock-held ((chat-session-lock session))
      (setf (chat-session-live-token-history session) nil))))

(defun stop-chat-session (session)
  (when (chat-session-p session)
    (let ((th nil))
      (bt:with-lock-held ((chat-session-lock session))
        (setf (chat-session-queue session) nil
              (chat-session-processing session) nil
              (chat-session-live-token-history session) nil
              th (chat-session-thread session)
              (chat-session-thread session) nil))
      (when (and th (bt:thread-alive-p th))
        (ignore-errors (bt:destroy-thread th))))))


(defun tui-chat (prompt &key conversation on-token on-tool-call on-turn on-completion)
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
            (setf (conversation-chat-history convo) msgs)
            (when (and (boundp '*conversation*) (eq convo *conversation*))
              (setf *chat-history* msgs))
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
                 (let ((job nil))
                   (bt:with-lock-held ((chat-session-lock session))
                     (if (chat-session-queue session)
                         (progn
                           (setf job (pop (chat-session-queue session))
                                 (chat-session-processing session) t))
                         (progn
                           (setf (chat-session-processing session) nil
                                 (chat-session-thread session) nil)
                           (return))))
                   (destructuring-bind (next-prompt on-token on-tool-call on-turn on-completion) job
                     (let* ((convo (session-conversation session))
                            (stdout-capture (make-string-output-stream))
                            (reply (handler-case
                                       (let ((*standard-output* stdout-capture)
                                             (*error-output* stdout-capture))
                                         (tui-chat next-prompt
                                                   :conversation convo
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
                         (ignore-errors (funcall on-completion final-reply))))))))
             :name (format nil "tui-chat-worker-~a" (chat-session-id session)))))))


(defun enqueue-session-chat-message (session prompt &key on-token on-tool-call on-turn on-completion)
  (let ((job (list prompt on-token on-tool-call on-turn on-completion)))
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


(defun enqueue-chat-message (prompt &key session on-token on-tool-call on-turn on-completion)
  (if (chat-session-p session)
      (enqueue-session-chat-message session prompt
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
