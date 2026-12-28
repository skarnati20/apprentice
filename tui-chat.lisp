;;;; tui-chat.lisp

(in-package :apprentice)


(defvar *chat-thread* nil)
(defvar *tui-chat-lock*
  (bt:make-lock "tui-chat-lock"))
(defvar *chat-processing* nil)
(defvar *message-queue* nil)


(defun tui-chat (prompt &key on-token on-tool-call on-completion)
  (declare (ignore on-token on-tool-call on-completion))
  (let ((loop-fn (resolve-loop *loop*))
        (convo (ensure-conversation)))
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
                     (unwrap-options *options*))
            (setf (conversation-chat-history convo) msgs)
            (setf *chat-history* msgs)
            (format t "~a" content)))
        (error "Unknown loop: ~a" *loop*))))


(defun start-worker-thread (&key on-token on-tool-call on-completion)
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
                 (let ((reply (with-output-to-string (*standard-output*)
                                (handler-case
                                    (tui-chat next-prompt
                                              :on-token on-token
                                              :on-tool-call on-tool-call
                                              :on-completion on-completion)
                                  (error (c)
                                    (format t "Error: ~a" c))))))
                   (when on-completion
                     (ignore-errors (funcall on-completion reply)))))))
           :name "tui-chat-worker"))))


(defun enqueue-chat-message (prompt &key on-token on-tool-call on-completion)
  (bt:with-lock-held (*tui-chat-lock*)
    (setf *message-queue* (append *message-queue* (list prompt))))
  (start-worker-thread :on-token on-token
                       :on-tool-call on-tool-call
                       :on-completion on-completion))
