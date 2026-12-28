;;;; tui-input.lisp

(in-package :apprentice)


;;;; Input Modal


(defstruct input-state
  (buffer "")
  (cursor-pos 0))

(defun trim-input (input)
  (string-trim '(#\Space #\Tab #\Newline) input))

(defvar *current-modals* nil)

(defun stop-current-processing (&optional (modals *current-modals*))
  (bt:with-lock-held (*tui-chat-lock*)
    (setf *message-queue* nil)
    (setf *chat-processing* nil))
  (when (and *chat-thread* (bt:thread-alive-p *chat-thread*))
    (ignore-errors (bt:destroy-thread *chat-thread*)))
  (setf *chat-thread* nil)
  (when modals
    (let ((out-modal (find-modal :output modals)))
      (when out-modal
        (let ((state (modal-data out-modal)))
          (when state
            (setf (output-state-lines state)
                  (remove-if #'thinking-line-p (output-state-lines state)))
            (let ((win (modal-window out-modal)))
              (when win
                (render-output-window win state (eq out-modal (current-modal modals)))))))))))

(defun on-completion (reply &optional (modals *current-modals*))
  (when (and reply (not (string= reply "")))
    (cond
      ((listp modals)
       (commit-modal-reply reply modals))
      ((and (modal-p modals) (eq (modal-id modals) :output))
       (commit-modal-reply reply (list modals)))
      (t nil))))

(defun on-chat-completion (reply &optional (modals *current-modals*))
  (on-completion reply modals))

(defun slash-command-p (input)
  (and (plusp (length input))
       (char= (char input 0) #\/)))

(defun eval-slash-function (line modals)
  (let* ((line-split (remove "" (uiop:split-string (trim-input line) :separator " ")
                             :test #'string=))
         (cmd-name (first line-split))
         (args (cdr line-split))
         (is-clear (and cmd-name (string-equal (string-left-trim "/" cmd-name) "clear"))))
    (when is-clear
      (clear)
      (clear-output-modal modals))
    (let* ((result nil)
           (output (with-output-to-string (*standard-output*)
                     (setf result (apply #'dispatch-command cmd-name args)))))
      (cond
        (is-clear "Cleared conversation.")
        ((plusp (length output)) output)
        (result (format nil "~a" result))
        (t nil)))))

(defun handle-input (input modals)
  (let ((trimmed (trim-input input)))
    (when (plusp (length trimmed))
      (setf *current-modals* modals)
      (if (slash-command-p trimmed)
          (let ((res (eval-slash-function trimmed modals)))
            (add-modal-output (format nil "> ~a" trimmed) modals :markdown nil)
            (when (and res (not (string= res "")))
              (add-modal-output (format nil "~a" res) modals)))
          ;; Normal chat input: add prompt (and thinking/queued line) directly to data, then enqueue
          (progn
            (add-modal-prompt trimmed modals)
            (enqueue-chat-message trimmed
                                  :on-tool-call (lambda (name args result)
                                                  (add-modal-tool-call name args result modals))
                                  :on-completion (lambda (reply)
                                                   (on-completion reply modals))))))))

(defun render-input-window (win state active-p)
  (when win
    (crt:clear win)
    (let* ((h (max 3 (or (crt:height win) 3)))
           (w (max 3 (or (crt:width win) 3)))
           (color-pair (if active-p '(:cyan :black) '(:white :black)))
           (border-attr (if active-p '(:bold) '(:dim))))
      ;; Draw colored outline
      (crt:draw-rectangle win 0 0 h w :color-pair color-pair :attributes border-attr)
      (crt:add-string win " Input " :y 0 :x 2 :color-pair color-pair :attributes border-attr)
      ;; Render content inside outline
      (crt:add-string win "> " :y 1 :x 2)
      (let* ((buf (input-state-buffer state))
             (pos (input-state-cursor-pos state))
             (inner-w (max 1 (- w 6)))
             (disp-buf (if (> (length buf) inner-w)
                           (subseq buf (- (length buf) inner-w))
                           buf))
             (disp-pos (min pos inner-w)))
        (crt:add-string win disp-buf :y 1 :x 4)
        (when active-p
          (crt:move win 1 (+ 4 disp-pos))))
      (crt:refresh win))))

(defun input-submit (modal modals)
  (let* ((state (modal-data modal))
         (val (input-state-buffer state)))
    (setf (input-state-buffer state) "")
    (setf (input-state-cursor-pos state) 0)
    (render-input-window (modal-window modal) state t)
    (when (and val (plusp (length (trim-input val))))
      (handle-input val modals))))

(defun input-delete-char (modal)
  (let* ((state (modal-data modal))
         (buf (input-state-buffer state))
         (pos (input-state-cursor-pos state)))
    (when (and (plusp pos) (plusp (length buf)))
      (setf (input-state-buffer state)
            (concatenate 'string (subseq buf 0 (1- pos)) (subseq buf pos)))
      (decf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-move-left (modal)
  (let ((state (modal-data modal)))
    (when (> (input-state-cursor-pos state) 0)
      (decf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-move-right (modal)
  (let ((state (modal-data modal)))
    (when (< (input-state-cursor-pos state) (length (input-state-buffer state)))
      (incf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-insert-char (modal ch)
  (let* ((state (modal-data modal))
         (buf (input-state-buffer state))
         (pos (input-state-cursor-pos state)))
    (setf (input-state-buffer state)
          (concatenate 'string
                       (subseq buf 0 pos)
                       (string ch)
                       (subseq buf pos)))
    (incf (input-state-cursor-pos state))
    (render-input-window (modal-window modal) state t)))

(defun set-input-bindings (modal)
  (add-modal-binding modal #\newline
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (input-submit m modals)))
  (add-modal-binding modal #\return
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (input-submit m modals)))
  (add-modal-binding modal #\Backspace
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m)))
  (add-modal-binding modal #\Rubout
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m)))
  (add-modal-binding modal :backspace
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m)))
  (add-modal-binding modal :left
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-move-left m)))
  (add-modal-binding modal :right
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-move-right m)))
  (add-modal-binding modal (list (code-char 24) #\o)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal #\Tab
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal :escape
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'tui-exit nil))))

(defun create-input-modal (h w &optional (y 0) (x 0))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :input-blocking t))
         (state (make-input-state))
         (modal (make-modal
                 :id :input
                 :window win
                 :text-p t
                 :activatable-p t
                 :data state
                 :geometry-fn (lambda (sh sw) (declare (ignore sh sw)) (list y x h w))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (st (modal-data m))
                                    (active-p (eq m (current-modal modals))))
                                (when (and w st)
                                  (render-input-window w st active-p)))))))
    (set-input-bindings modal)
    modal))
