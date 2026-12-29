;;;; tui-status.lisp

(in-package :apprentice)


;;;; Status Modal & Token Statistics


(declaim (ftype function status-command-hint-spans))

(defvar *live-token-history* nil
  "In-progress turn list updated on every model turn during an active loop,
   so token statistics in the status bar update live between tool calls.")

(defun set-live-token-history (msgs &optional output-id)
  (let* ((id (or output-id (workspace-active-output-id)))
         (sess (and id *tui-workspace* (gethash id (tui-workspace-sessions *tui-workspace*)))))
    (if sess
        (set-session-live-token-history sess msgs)
        (bt:with-lock-held (*output-lock*)
          (setf *live-token-history* msgs)))))

(defun clear-live-token-history (&optional output-id)
  (let* ((id (or output-id (workspace-active-output-id)))
         (sess (and id *tui-workspace* (gethash id (tui-workspace-sessions *tui-workspace*)))))
    (if sess
        (clear-session-live-token-history sess)
        (bt:with-lock-held (*output-lock*)
          (setf *live-token-history* nil)))))

(defun active-token-history ()
  "Return the turn history to display in the status bar for the active output pane."
  (let* ((active-id (workspace-active-output-id))
         (sess (and active-id *tui-workspace*
                    (gethash active-id (tui-workspace-sessions *tui-workspace*)))))
    (cond
      ((and sess (chat-session-live-token-history sess))
       (chat-session-live-token-history sess))
      ((and sess (chat-session-conversation sess))
       (conversation-chat-history (chat-session-conversation sess)))
      (*live-token-history* *live-token-history*)
      (t *chat-history*))))

(defun history-token-stats (history)
  "Compute (values ctx-tokens total-in total-out total-cached total-reasoning)
   from a list of TURN structs. CTX-TOKENS is the latest turn's input + output."
  (let ((ctx-tokens 0)
        (total-in 0)
        (total-out 0)
        (total-cached 0)
        (total-reasoning 0))
    (dolist (turn history)
      (let ((u (and (turn-p turn) (turn-usage turn))))
        (when u
          (let ((in (or (usage-input-tokens u) 0))
                (out (or (usage-output-tokens u) 0))
                (cached (or (usage-cached-tokens u) 0))
                (reasoning (or (usage-reasoning-tokens u) 0)))
            (incf total-in in)
            (incf total-out out)
            (incf total-cached cached)
            (incf total-reasoning reasoning)
            (setf ctx-tokens (+ in out))))))
    (values ctx-tokens total-in total-out total-cached total-reasoning)))

(defun format-token-count (n)
  "Format integer token count N compactly (e.g. 842, 12.4k, 1M)."
  (cond
    ((>= n 1000000)
     (let ((tenths (round (/ n 100000.0))))
       (if (zerop (mod tenths 10))
           (format nil "~dM" (truncate tenths 10))
           (format nil "~,1fM" (/ tenths 10.0)))))
    ((>= n 1000)
     (let ((tenths (round (/ n 100.0))))
       (if (zerop (mod tenths 10))
           (format nil "~dk" (truncate tenths 10))
           (format nil "~,1fk" (/ tenths 10.0)))))
    (t
     (format nil "~d" n))))

(defun status-string ()
  (let ((count (workspace-output-count)))
    (if (> count 1)
        (format nil "Model: ~a | Loop: ~a | Layout: ~a (~d) | C-w: layout | Anchor: ~a"
                (ignore-errors (model))
                (ignore-errors (current-loop))
                (workspace-layout-label)
                count
                *anchor-dir*)
        (format nil "Model: ~a | Loop: ~a | C-x o: switch | C-n: new | Anchor: ~a"
                (ignore-errors (model))
                (ignore-errors (current-loop))
                *anchor-dir*))))

(defun status-token-string ()
  "Format right-aligned token status as 'tokens / context-window' (or 'tokens' if no window is set)."
  (let* ((ctx (history-token-stats (active-token-history)))
         (window (and (boundp '*model*)
                      (model-p *model*)
                      (model-context-window *model*))))
    (if (and (numberp window) (plusp window))
        (format nil "~a / ~a"
                (format-token-count ctx)
                (format-token-count window))
        (format-token-count ctx))))

(defun render-status-spans (win spans y start-x max-w)
  "Render styled (text attrs fg) SPANS on row Y starting at START-X, clipped to MAX-W."
  (when (plusp max-w)
    (let ((col 0))
      (dolist (span spans)
        (when (< col max-w)
          (destructuring-bind (str attrs fg) span
            (let* ((avail (- max-w col))
                   (chunk (if (> (length str) avail) (subseq str 0 avail) str))
                   (clen (length chunk)))
              (when (plusp clen)
                (crt:add-string win chunk
                                :y y :x (+ start-x col)
                                :attributes attrs
                                :fgcolor fg)
                (incf col clen)))))))))

(defun render-status-window (win active-p &optional modals)
  (when win
    (bt:with-lock-held (*output-lock*)
      (crt:clear win)
      (let* ((h (or (crt:height win) 0))
             (w (or (crt:width win) 0))
             (color-pair (if active-p '(:cyan :black) '(:white :black)))
             (border-attr (if active-p '(:bold) '(:dim))))
        ;; Draw colored outline
        (draw-box-outline win " Status " color-pair border-attr)
        ;; Render left status (or active command completion hint) and right-aligned tokens
        (when (and (>= h 3) (>= w 5))
          (let* ((hint-spans (when (and modals (fboundp 'status-command-hint-spans))
                               (status-command-hint-spans modals)))
                 (right-str (status-token-string))
                 (inner-w (- w 4))
                 (right-len (length right-str)))
            (if (<= right-len inner-w)
                (let* ((max-left (max 0 (- inner-w right-len 2)))
                       (right-x (+ 2 (- inner-w right-len))))
                  (if hint-spans
                      (render-status-spans win hint-spans 1 2 max-left)
                      (let* ((left-str (status-string))
                             (disp-left (if (> (length left-str) max-left)
                                            (subseq left-str 0 max-left)
                                            left-str)))
                        (when (plusp (length disp-left))
                          (crt:add-string win disp-left :y 1 :x 2))))
                  (crt:add-string win right-str :y 1 :x right-x))
                (let ((disp-right (subseq right-str 0 inner-w)))
                  (crt:add-string win disp-right :y 1 :x 2)))))
        (crt:refresh win)))))

(defun refresh-status-modal (modals)
  "Re-render the :status modal in MODALS if present."
  (when (listp modals)
    (let ((st-modal (find-modal :status modals)))
      (when (and st-modal (modal-window st-modal))
        (render-status-window (modal-window st-modal)
                              (eq st-modal (current-modal modals))
                              modals)))))

(defun create-status-modal (h w &optional (y 0) (x 0))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :input-blocking t))
         (modal (make-modal
                 :id :status
                 :window win
                 :text-p nil
                 :activatable-p nil
                 :geometry-fn (lambda (sh sw) (nth-value 2 (compute-layout sh sw)))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (active-p (eq m (current-modal modals))))
                                (when w
                                  (render-status-window w active-p modals)))))))
    modal))
