;;;; input.lisp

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
  ;; Two-list zipper of CHARACTER and PASTE-ITEM elements:
  ;; BEFORE holds items left of the cursor in reverse order;
  ;; AFTER holds items right of the cursor in forward order.
  ;; Each PASTE-ITEM is treated as one atomic unit for movement and deletion.
  (before nil)
  (after nil)
  (next-paste-id 1)
  ;; Active Tab-completion cycling state
  (completion-seed nil)
  (completion-index 0))

(defun make-paste-pill (id text)
  "Construct a PASTE-ITEM with a concise pill label."
  (let* ((nl-count (count #\Newline text))
         (label (if (plusp nl-count)
                    (format nil "[Pasted text #~d +~d line~:p]" id nl-count)
                    (format nil "[Pasted text #~d (~d chars)]" id (length text)))))
    (make-paste-item :id id :text text :label label)))

(defun input-state-items (state)
  "Return the full ordered list of items in STATE."
  (revappend (input-state-before state) (input-state-after state)))

(defun input-items->string (items &key (expand t))
  "Serialize ITEMS into a string, either expanding paste pills (EXPAND = T)
   or keeping their compact display labels (EXPAND = NIL)."
  (with-output-to-string (out)
    (dolist (it items)
      (cond
        ((characterp it) (write-char it out))
        ((paste-item-p it)
         (write-string (if expand (paste-item-text it) (paste-item-label it)) out))))))

(defun input-item-display-width (it)
  (cond
    ((characterp it) 1)
    ((paste-item-p it) (length (paste-item-label it)))
    (t 0)))

(defun input-cursor-column (state)
  "Visual column offset of the cursor in STATE."
  (let ((col 0))
    (dolist (it (input-state-before state) col)
      (incf col (input-item-display-width it)))))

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

(defun input-plain-text-p (state)
  "Return T when STATE is non-empty and contains only plain characters (no paste pills)."
  (let ((before (input-state-before state))
        (after (input-state-after state)))
    (and (or before after)
         (every #'characterp before)
         (every #'characterp after))))

(defun reset-input-completion (state)
  "Clear any active Tab-completion cycling state."
  (setf (input-state-completion-seed state) nil
        (input-state-completion-index state) 0))

(defun set-input-text (state text)
  "Replace STATE's buffer with plain string TEXT and move cursor to the end."
  (setf (input-state-before state) (nreverse (coerce text 'list))
        (input-state-after state) nil))

(defun clear-input-state (state)
  "Reset STATE's buffer, paste counter, and completion cycling state."
  (setf (input-state-before state) nil
        (input-state-after state) nil
        (input-state-next-paste-id state) 1)
  (reset-input-completion state))


;;;; Command Completion & Status Hint


(defun input-completion-info (state)
  "Return command-completion metadata plist for STATE's current input, or NIL."
  (when (input-plain-text-p state)
    (let ((text (input-items->string (input-state-items state) :expand t)))
      (command-completion-info text
                               (input-state-completion-seed state)
                               (input-state-completion-index state)))))

(defun status-command-hint-spans (&optional modals)
  "Return styled (text attrs fg) spans for the Status bar when :input is active
   and contains a potentially valid slash command, or NIL to show default status."
  (let ((modal-list (or modals *active-modals*)))
    (when (listp modal-list)
      (let ((active (current-modal modal-list)))
        (when (and active (eq (modal-id active) :input))
          (let ((state (modal-data active)))
            (when (input-state-p state)
              (let ((info (input-completion-info state)))
                (when info
                  (format-command-hint-spans info))))))))))

(defun cycle-input-completion (state matches prefix direction
                               &key name-fn single-fn format-fn seed-plist)
  "Apply or cycle through completion MATCHES in STATE."
  (let ((count (length matches))
        (seed (input-state-completion-seed state)))
    (when (plusp count)
      (cond
        ((= count 1)
         (reset-input-completion state)
         (set-input-text state (funcall single-fn (first matches))))
        (seed
         (let ((next-idx (mod (+ (input-state-completion-index state) direction) count)))
           (setf (input-state-completion-index state) next-idx)
           (set-input-text state (funcall format-fn (nth next-idx matches)))))
        (t
         (let* ((exact-first (string-equal prefix (funcall name-fn (first matches))))
                (start-idx (cond
                             (exact-first (mod direction count))
                             ((minusp direction) (1- count))
                             (t 0))))
           (setf (input-state-completion-seed state) seed-plist
                 (input-state-completion-index state) start-idx)
           (set-input-text state (funcall format-fn (nth start-idx matches)))))))))

(defun input-tab-complete (modal &optional (direction 1))
  "Autocomplete (or cycle) slash commands and arguments in MODAL."
  (let ((state (modal-data modal)))
    (when (and state (input-plain-text-p state))
      (let ((info (input-completion-info state)))
        (when info
          (let ((matches (getf info :matches))
                (prefix (or (getf info :prefix) "")))
            (case (getf info :phase)
              (:command
               (let ((leading (or (getf info :leading) "")))
                 (cycle-input-completion
                  state matches prefix direction
                  :name-fn #'command-name
                  :single-fn (lambda (cmd)
                               (format nil "~a/~a~:[~; ~]"
                                       leading
                                       (command-name cmd)
                                       (plusp (length (command-args cmd)))))
                  :format-fn (lambda (cmd)
                               (format nil "~a/~a" leading (command-name cmd)))
                  :seed-plist (list :phase :command :leading leading :prefix prefix))))
              (:arg
               (let ((head (or (getf info :head) ""))
                     (cmd (getf info :command))
                     (arg-index (getf info :arg-index)))
                 (cycle-input-completion
                  state matches prefix direction
                  :name-fn #'identity
                  :single-fn (lambda (val) (concatenate 'string head val))
                  :format-fn (lambda (val) (concatenate 'string head val))
                  :seed-plist (list :phase :arg
                                    :command-name (command-name cmd)
                                    :arg-index arg-index
                                    :prefix prefix
                                    :head head)))))))))))


;;;; Rendering & Editing


(defun input-title-string ()
  (let ((count (workspace-output-count)))
    (if (> count 1)
        (let ((active-id (workspace-active-output-id))
              (pos (workspace-active-output-position)))
          (format nil " Input -> Output #~d (~d/~d) "
                  (output-modal-number active-id)
                  (1+ pos)
                  count))
        " Input ")))

(defun render-input-window (win state active-p &key (title-fn #'input-title-string))
  (with-modal-frame (win h w)
    (multiple-value-bind (color-pair border-attr) (modal-border-style active-p)
      (draw-box-outline win (funcall title-fn) color-pair border-attr)
      ;; Render content inside outline with horizontal scrolling around cursor
      (cond
        ((and (>= h 3) (>= w 7))
         (crt:add-string win "> " :y 1 :x 2)
         (let* ((items (input-state-items state))
                (inner-w (- w 6))
                (cursor-col (input-cursor-column state))
                (view-start (max 0 (- cursor-col (max 0 (1- inner-w)))))
                (view-end (+ view-start inner-w))
                (visible-spans (slice-spans (input-items->spans items) view-start view-end)))
           (render-styled-spans win visible-spans 1 4 inner-w)
           (when active-p
             (let ((disp-col (min (max 0 (- cursor-col view-start)) inner-w)))
               (crt:move win 1 (+ 4 disp-col))))))
        ((and (>= h 3) (>= w 4))
         (crt:add-string win ">" :y 1 :x 2)
         (when active-p
           (crt:move win 1 2)))
        (active-p
         (crt:move win 0 0))))))

(defun input-submit (modal modals on-submit)
  (let* ((state (modal-data modal))
         (items (input-state-items state))
         (expanded (input-items->string items :expand t))
         (display (input-items->string items :expand nil)))
    (clear-input-state state)
    (when (and on-submit (plusp (length (trim-input expanded))))
      (funcall on-submit expanded modals display))))

(defun input-delete-char (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (pop (input-state-before state))))

(defun input-move-left (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (when (input-state-before state)
      (push (pop (input-state-before state)) (input-state-after state)))))

(defun input-move-right (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (when (input-state-after state)
      (push (pop (input-state-after state)) (input-state-before state)))))

(defun input-insert-char (modal ch)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (push ch (input-state-before state))))

(defun input-insert-paste (modal text)
  "Insert bracketed pasted TEXT into MODAL.
   Short single-line pastes insert as plain characters; multi-line or long pastes
   collapse into an atomic PASTE-ITEM pill."
  (when (and text (plusp (length text)))
    (let ((state (modal-data modal))
          (multi-line (find #\Newline text)))
      (reset-input-completion state)
      (if (and (not multi-line) (<= (length text) *paste-collapse-threshold*))
          (loop for ch across text do
            (push ch (input-state-before state)))
          (let ((pill (make-paste-pill (input-state-next-paste-id state) text)))
            (incf (input-state-next-paste-id state))
            (push pill (input-state-before state)))))))

(defun input-scroll-output (modals delta)
  "Scroll the active target output modal vertically by DELTA lines."
  (let ((target (or (find-modal (workspace-active-output-id) modals)
                    (find-if (lambda (m)
                               (and (output-modal-p m)
                                    (modal-visible-p m)))
                             modals))))
    (when target
      (text-view-scroll-viewport target delta))))


;;;; Bindings & Constructor


(defun set-input-bindings (modal &key (on-submit #'handle-input))
  (add-modal-binding modal #\Tab
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-tab-complete m 1))
                     "Autocomplete command or argument")
  (add-modal-binding modal :back-tab
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-tab-complete m -1))
                     "Cycle previous completion candidate")
  (bind-keys modal (list #\newline #\return)
             (lambda (m modals &rest args)
               (declare (ignore args))
               (input-submit m modals on-submit))
             "Submit prompt or slash command")
  (bind-keys modal (list #\Backspace #\Rubout :backspace)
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
  (add-modal-binding modal :wheel-up
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (input-scroll-output modals (- *mouse-scroll-lines*)))
                     "Scroll active output up")
  (add-modal-binding modal :wheel-down
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (input-scroll-output modals *mouse-scroll-lines*))
                     "Scroll active output down")
  (add-modal-binding modal (code-char 12)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :prev-output-target))
                     "Switch input to previous output window")
  (add-modal-binding modal (code-char 18)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :next-output-target))
                     "Switch input to next output window")
  (add-modal-binding modal (code-char 16)
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (let ((clip (paste-from-system-clipboard)))
                         (when (and clip (plusp (length clip)))
                           (input-insert-paste m clip))))
                     "Paste from system clipboard")
  (add-modal-binding modal :escape
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'tui-exit nil))
                     "Exit the TUI"))

(defun create-input-modal (h w &key (y 0) (x 0)
                                    (on-submit #'handle-input)
                                    (title-fn #'input-title-string))
  (let* ((win (make-modal-window h w :y y :x x))
         (state (make-input-state))
         (modal (make-modal
                 :id :input
                 :window win
                 :keymap (make-modal-keymap *global-keymap*)
                 :text-p t
                 :activatable-p t
                 :data state
                 :on-char-fn #'input-insert-char
                 :on-paste-fn #'input-insert-paste
                 :geometry-fn (lambda (sh sw) (nth-value 1 (compute-layout sh sw)))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (st (modal-data m))
                                    (active-p (eq m (current-modal (or modals *active-modals*)))))
                                (when (and w st)
                                  (render-input-window w st active-p :title-fn title-fn)))))))
    (set-input-bindings modal :on-submit on-submit)
    (enable-click-switch-binding modal)
    modal))
