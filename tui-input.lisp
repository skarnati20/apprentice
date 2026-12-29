;;;; tui-input.lisp

(in-package :apprentice)


;;;; Input Modal & Paste Pills


(defparameter *paste-collapse-threshold* 100
  "Single-line pastes longer than this many characters (or any multi-line paste)
   are collapsed into a compact inline pill in the input field.")

(defstruct paste-item
  id
  text
  label)

(defstruct input-state
  ;; Vector or list of CHARACTER and PASTE-ITEM elements; each PASTE-ITEM is
  ;; treated as one atomic unit for cursor movement and backspace deletion.
  (items nil)
  (cursor-pos 0)
  (next-paste-id 1))

(defun trim-input (input)
  (string-trim '(#\Space #\Tab #\Newline #\Return) input))

(defun make-paste-pill (id text)
  "Construct a PASTE-ITEM with a concise Claude Code-style pill label."
  (let* ((nl-count (count #\Newline text))
         (label (if (plusp nl-count)
                    (format nil "[Pasted text #~d +~d line~:p]" id nl-count)
                    (format nil "[Pasted text #~d (~d chars)]" id (length text)))))
    (make-paste-item :id id :text text :label label)))

(defun input-items->expanded-string (items)
  "Expand ITEMS into the full text string sent to the model (unwrapping all paste pills)."
  (with-output-to-string (out)
    (dolist (it items)
      (cond
        ((characterp it) (write-char it out))
        ((paste-item-p it) (write-string (paste-item-text it) out))))))

(defun input-items->display-string (items)
  "Format ITEMS into the compact display string shown in the Input and Output modals
   (keeping paste pills collapsed)."
  (with-output-to-string (out)
    (dolist (it items)
      (cond
        ((characterp it) (write-char it out))
        ((paste-item-p it) (write-string (paste-item-label it) out))))))

(defun input-item-display-width (it)
  (cond
    ((characterp it) 1)
    ((paste-item-p it) (length (paste-item-label it)))
    (t 0)))

(defun input-cursor-column (items cursor-pos)
  "Visual column offset of CURSOR-POS in ITEMS."
  (let ((col 0))
    (loop for it in items
          for i from 0 below cursor-pos
          do (incf col (input-item-display-width it)))
    col))

(defun input-items->spans (items)
  "Convert ITEMS into a list of (text attrs fg) spans for rendering in the input box."
  (let ((spans nil)
        (buf (make-string-output-stream)))
    (flet ((flush-text ()
             (let ((s (get-output-stream-string buf)))
               (when (plusp (length s))
                 (push (list s nil nil) spans)))))
      (dolist (it items)
        (cond
          ((characterp it)
           (write-char it buf))
          ((paste-item-p it)
           (flush-text)
           (push (list (paste-item-label it) '(:bold) :yellow) spans))))
      (flush-text))
    (nreverse spans)))

(defun stop-current-processing (&optional modals)
  (bt:with-lock-held (*tui-chat-lock*)
    (setf *message-queue* nil)
    (setf *chat-processing* nil))
  (close-active-stream)
  (clear-live-token-history)
  (when (and *chat-thread* (bt:thread-alive-p *chat-thread*))
    (ignore-errors (bt:destroy-thread *chat-thread*)))
  (setf *chat-thread* nil)
  (when modals
    (let ((out-modal (find-modal :output modals)))
      (when out-modal
        (let ((state (modal-data out-modal)))
          (when state
            (bt:with-lock-held (*output-lock*)
              (setf (output-state-lines state)
                    (remove-if #'active-reply-line-p (output-state-lines state))))
            (let ((win (modal-window out-modal)))
              (when win
                (render-output-window win state (eq out-modal (current-modal modals)))))))))
    (refresh-status-modal modals)))

(defun on-completion (reply &optional modals)
  (clear-live-token-history)
  (cond
    ((listp modals)
     (commit-modal-reply reply modals)
     (refresh-status-modal modals))
    ((and (modal-p modals) (eq (modal-id modals) :output))
     (commit-modal-reply reply (list modals)))
    (t nil)))

(defun on-chat-completion (reply &optional modals)
  (on-completion reply modals))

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

(defun handle-input (input modals &optional display-text)
  (let ((trimmed (trim-input input))
        (disp (trim-input (or display-text input))))
    (when (plusp (length trimmed))
      (if (slash-command-p trimmed)
          (let ((res (eval-slash-function trimmed modals)))
            (add-modal-output (format nil "> ~a" disp) modals :markdown nil)
            (when (and res (not (string= res "")))
              (add-modal-output (format nil "~a" res) modals))
            (refresh-status-modal modals))
          ;; Normal chat input: display compact pill text in Output, send full expanded text to model
          (progn
            (add-modal-prompt disp modals)
            (enqueue-chat-message trimmed
                                  :on-token (lambda (chunk)
                                              (append-modal-stream-token chunk modals))
                                  :on-tool-call (lambda (name args result)
                                                  (add-modal-tool-call name args result modals))
                                  :on-turn (lambda (turn msgs)
                                             (declare (ignore turn))
                                             (set-live-token-history msgs)
                                             (refresh-status-modal modals))
                                  :on-completion (lambda (reply)
                                                   (on-completion reply modals))))))))

(defun render-input-window (win state active-p)
  (when win
    (crt:clear win)
    (let* ((h (or (crt:height win) 0))
           (w (or (crt:width win) 0))
           (color-pair (if active-p '(:cyan :black) '(:white :black)))
           (border-attr (if active-p '(:bold) '(:dim))))
      ;; Draw colored outline
      (draw-box-outline win " Input " color-pair border-attr)
      ;; Render content inside outline with horizontal scrolling around cursor
      (cond
        ((and (>= h 3) (>= w 7))
         (crt:add-string win "> " :y 1 :x 2)
         (let* ((items (input-state-items state))
                (pos (input-state-cursor-pos state))
                (inner-w (- w 6))
                (cursor-col (input-cursor-column items pos))
                (view-start (max 0 (- cursor-col (max 0 (1- inner-w)))))
                (view-end (+ view-start inner-w))
                (spans (input-items->spans items))
                (col 0))
           (dolist (span spans)
             (destructuring-bind (str attrs fg) span
               (let* ((span-len (length str))
                      (span-start col)
                      (span-end (+ col span-len)))
                 (when (and (< span-start view-end) (> span-end view-start))
                   (let* ((clip-s (max 0 (- view-start span-start)))
                          (clip-e (min span-len (- view-end span-start)))
                          (visible (subseq str clip-s clip-e))
                          (screen-x (+ 4 (- (+ span-start clip-s) view-start))))
                     (when (plusp (length visible))
                       (crt:add-string win visible
                                       :y 1 :x screen-x
                                       :attributes attrs
                                       :fgcolor fg))))
                 (incf col span-len))))
           (when active-p
             (let ((disp-col (min (max 0 (- cursor-col view-start)) inner-w)))
               (crt:move win 1 (+ 4 disp-col))))))
        ((and (>= h 3) (>= w 4))
         (crt:add-string win ">" :y 1 :x 2)
         (when active-p
           (crt:move win 1 2)))
        (active-p
         (crt:move win 0 0)))
      (crt:refresh win))))

(defun insert-items-at (items pos new-items)
  (append (subseq items 0 pos) new-items (subseq items pos)))

(defun input-submit (modal modals)
  (let* ((state (modal-data modal))
         (items (input-state-items state))
         (expanded (input-items->expanded-string items))
         (display (input-items->display-string items)))
    (setf (input-state-items state) nil
          (input-state-cursor-pos state) 0
          (input-state-next-paste-id state) 1)
    (render-input-window (modal-window modal) state t)
    (when (plusp (length (trim-input expanded)))
      (handle-input expanded modals display))))

(defun input-delete-char (modal)
  (let* ((state (modal-data modal))
         (items (input-state-items state))
         (pos (input-state-cursor-pos state)))
    (when (and (plusp pos) items)
      (setf (input-state-items state)
            (append (subseq items 0 (1- pos)) (subseq items pos)))
      (decf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-move-left (modal)
  (let ((state (modal-data modal)))
    (when (> (input-state-cursor-pos state) 0)
      (decf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-move-right (modal)
  (let ((state (modal-data modal)))
    (when (< (input-state-cursor-pos state) (length (input-state-items state)))
      (incf (input-state-cursor-pos state))
      (render-input-window (modal-window modal) state t))))

(defun input-insert-char (modal ch)
  (let* ((state (modal-data modal))
         (items (input-state-items state))
         (pos (input-state-cursor-pos state)))
    (setf (input-state-items state) (insert-items-at items pos (list ch)))
    (incf (input-state-cursor-pos state))
    (render-input-window (modal-window modal) state t)))

(defun input-insert-paste (modal text)
  "Insert bracketed pasted TEXT into MODAL.
   Short single-line pastes insert as plain characters; multi-line or long pastes
   collapse into an atomic PASTE-ITEM pill."
  (when (and text (plusp (length text)))
    (let* ((state (modal-data modal))
           (items (input-state-items state))
           (pos (input-state-cursor-pos state))
           (multi-line (find #\Newline text)))
      (if (and (not multi-line) (<= (length text) *paste-collapse-threshold*))
          (let ((chars (coerce text 'list)))
            (setf (input-state-items state) (insert-items-at items pos chars))
            (incf (input-state-cursor-pos state) (length chars)))
          (let ((pill (make-paste-pill (input-state-next-paste-id state) text)))
            (incf (input-state-next-paste-id state))
            (setf (input-state-items state) (insert-items-at items pos (list pill)))
            (incf (input-state-cursor-pos state))))
      (render-input-window (modal-window modal) state t))))

(defun set-input-bindings (modal)
  (add-modal-binding modal #\newline
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (input-submit m modals))
                     "Submit prompt or slash command")
  (add-modal-binding modal #\return
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (input-submit m modals))
                     "Submit prompt or slash command")
  (add-modal-binding modal #\Backspace
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m))
                     "Delete character or paste pill before cursor")
  (add-modal-binding modal #\Rubout
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m))
                     "Delete character or paste pill before cursor")
  (add-modal-binding modal :backspace
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-char m))
                     "Delete character or paste pill before cursor")
  (add-modal-binding modal :left
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-move-left m))
                     "Move cursor left")
  (add-modal-binding modal :right
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-move-right m))
                     "Move cursor right")
  (add-modal-binding modal (code-char 16)
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (let ((clip (paste-from-system-clipboard)))
                         (when (and clip (plusp (length clip)))
                           (input-insert-paste m clip))))
                     "Paste from system clipboard")
  (add-modal-binding modal (list (code-char 24) #\o)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal))
                     "Switch focus to next modal")
  (add-modal-binding modal :escape
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'tui-exit nil))
                     "Exit the TUI"))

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
                 :geometry-fn (lambda (sh sw) (nth-value 1 (compute-layout sh sw)))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (st (modal-data m))
                                    (active-p (eq m (current-modal modals))))
                                (when (and w st)
                                  (render-input-window w st active-p)))))))
    (set-input-bindings modal)
    modal))
