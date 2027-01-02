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
  ;; Horizontal viewport scroll offset (in display columns)
  (view-start 0)
  ;; Half-open item-index selection [sel-start, sel-end) and active mouse drag anchor
  (sel-start nil)
  (sel-end nil)
  (drag-anchor nil)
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

(defun input-index->column (items idx)
  "Visual column offset of item index IDX in ITEMS."
  (let ((col 0))
    (loop for it in items
          for i from 0 below idx
          do (incf col (input-item-display-width it)))
    col))

(defun input-column->index (items vcol)
  "Map 0-based visual column VCOL to an item index in ITEMS (0 .. N)."
  (let ((col 0))
    (loop for it in items
          for idx from 0
          for w = (input-item-display-width it)
          do (when (< vcol (+ col w))
               (return-from input-column->index idx))
             (incf col w))
    (length items)))

(defun input-set-cursor-index (state idx)
  "Move the zipper cursor in STATE to item index IDX (clamped to 0 .. N)."
  (let* ((items (input-state-items state))
         (n (length items))
         (pos (min n (max 0 idx))))
    (setf (input-state-before state) (nreverse (subseq items 0 pos))
          (input-state-after state) (subseq items pos))
    nil))

(defun input-selection-bounds (state)
  "Return (values start end) half-open item indices if STATE has a non-empty selection, else (values nil nil)."
  (let ((s (input-state-sel-start state))
        (e (input-state-sel-end state)))
    (if (and s e (< s e))
        (values s e)
        (values nil nil))))

(defun input-clear-selection-state (state)
  "Clear any active selection and drag state in STATE. Returns T if a selection was active."
  (let ((had-sel (not (null (input-selection-bounds state)))))
    (setf (input-state-sel-start state) nil
          (input-state-sel-end state) nil
          (input-state-drag-anchor state) nil)
    had-sel))

(defun input-clear-selection (modal)
  "Clear any active text selection on MODAL. Returns T if a selection was cleared."
  (let ((state (modal-data modal)))
    (when state
      (input-clear-selection-state state))))

(defun input-delete-selection (state)
  "Delete the active selection in STATE, placing cursor at its start. Returns T if deleted."
  (multiple-value-bind (s e) (input-selection-bounds state)
    (when (and s e (< s e))
      (let* ((items (input-state-items state))
             (n (length items))
             (cs (min n (max 0 s)))
             (ce (min n (max cs e))))
        (setf (input-state-before state) (nreverse (subseq items 0 cs))
              (input-state-after state) (subseq items ce)
              (input-state-sel-start state) nil
              (input-state-sel-end state) nil
              (input-state-drag-anchor state) nil)
        (reset-input-completion state)
        t))))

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
  (input-clear-selection-state state)
  (setf (input-state-before state) (nreverse (coerce text 'list))
        (input-state-after state) nil))

(defun clear-input-state (state)
  "Reset STATE's buffer, paste counter, selection, and completion cycling state."
  (input-clear-selection-state state)
  (setf (input-state-before state) nil
        (input-state-after state) nil
        (input-state-view-start state) 0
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
      (input-clear-selection-state state)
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
  (let* ((count (workspace-output-count))
         (active-id (workspace-active-output-id))
         (custom-name (workspace-output-name active-id)))
    (cond
      ((> count 1)
       (let ((pos (workspace-active-output-position)))
         (format nil " Input -> ~a (~d/~d) "
                 (workspace-output-display-name active-id)
                 (1+ pos)
                 count)))
      (custom-name
       (format nil " Input -> ~a " custom-name))
      (t
       " Input "))))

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
                (view-start (max 0 (min (or (input-state-view-start state) 0) cursor-col))))
           (when (>= cursor-col (+ view-start inner-w))
             (setf view-start (max 0 (- cursor-col (max 0 (1- inner-w))))))
           (setf (input-state-view-start state) view-start)
           (let* ((view-end (+ view-start inner-w))
                  (visible-spans (slice-spans (input-items->spans items) view-start view-end)))
             (multiple-value-bind (sel-s sel-e) (input-selection-bounds state)
               (let* ((vis-sel-s (and active-p sel-s
                                      (max 0 (- (input-index->column items sel-s) view-start))))
                      (vis-sel-e (and active-p sel-e
                                      (min inner-w (- (input-index->column items sel-e) view-start)))))
                 (if (and vis-sel-s vis-sel-e (< vis-sel-s vis-sel-e))
                     (render-styled-spans win visible-spans 1 4 inner-w vis-sel-s vis-sel-e)
                     (render-styled-spans win visible-spans 1 4 inner-w))))
             (when active-p
               (let ((disp-col (min (max 0 (- cursor-col view-start)) inner-w)))
                 (crt:move win 1 (+ 4 disp-col)))))))
        ((and (>= h 3) (>= w 4))
         (crt:add-string win ">" :y 1 :x 2)
         (when active-p
           (crt:move win 1 2)))
        (active-p
         (crt:move win 0 0))))))

(defun input-restore-queued-job (modal job)
  "Restore a popped QUEUED-CHAT-JOB back into Input MODAL's buffer for editing.
   If MODAL already contains draft text, prepends the recalled message before it."
  (let ((state (and modal (modal-data modal))))
    (when (and (input-state-p state) (queued-chat-job-p job))
      (let* ((recalled (or (copy-list (queued-chat-job-items job))
                           (coerce (or (queued-chat-job-display job)
                                       (queued-chat-job-prompt job)
                                       "")
                                   'list)))
             (existing (input-state-items state))
             (combined (cond
                         ((and recalled existing)
                          (append recalled (list #\Space) existing))
                         (recalled recalled)
                         (t existing))))
        (input-clear-selection-state state)
        (reset-input-completion state)
        (setf (input-state-before state) (nreverse combined)
              (input-state-after state) nil)
        nil))))

(defun input-submit (modal modals on-submit)
  (let* ((state (modal-data modal))
         (items (input-state-items state))
         (expanded (input-items->string items :expand t))
         (display (input-items->string items :expand nil)))
    (clear-input-state state)
    (when (and on-submit (plusp (length (trim-input expanded))))
      (funcall on-submit expanded modals display items))))

(defun input-delete-char (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (unless (input-delete-selection state)
      (pop (input-state-before state)))))

(defun input-delete-forward (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (unless (input-delete-selection state)
      (pop (input-state-after state)))))

(defun input-move-left (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (multiple-value-bind (s e) (input-selection-bounds state)
      (declare (ignore e))
      (if s
          (progn
            (input-clear-selection-state state)
            (input-set-cursor-index state s))
          (when (input-state-before state)
            (push (pop (input-state-before state)) (input-state-after state)))))))

(defun input-move-right (modal)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (multiple-value-bind (s e) (input-selection-bounds state)
      (declare (ignore s))
      (if e
          (progn
            (input-clear-selection-state state)
            (input-set-cursor-index state e))
          (when (input-state-after state)
            (push (pop (input-state-after state)) (input-state-before state)))))))

(defun input-insert-char (modal ch)
  (let ((state (modal-data modal)))
    (reset-input-completion state)
    (input-delete-selection state)
    (push ch (input-state-before state))))

(defun input-insert-paste (modal text)
  "Insert bracketed pasted TEXT into MODAL, replacing any active selection.
   Short single-line pastes insert as plain characters; multi-line or long pastes
   collapse into an atomic PASTE-ITEM pill."
  (when (and text (plusp (length text)))
    (let ((state (modal-data modal))
          (multi-line (find #\Newline text)))
      (reset-input-completion state)
      (input-delete-selection state)
      (if (and (not multi-line) (<= (length text) *paste-collapse-threshold*))
          (loop for ch across text do
            (push ch (input-state-before state)))
          (let ((pill (make-paste-pill (input-state-next-paste-id state) text)))
            (incf (input-state-next-paste-id state))
            (push pill (input-state-before state)))))))

(defun input-screen->item-index (state win screen-y screen-x &key allow-outside-p)
  "Map screen coordinate (SCREEN-Y, SCREEN-X) to an item index (0 .. N) in STATE/WIN, or NIL."
  (let* ((wy (crt:position-y win))
         (wx (crt:position-x win))
         (wh (or (crt:height win) 0))
         (ww (or (crt:width win) 0))
         (ly (- screen-y wy))
         (lx (- screen-x wx))
         (inner-w (- ww 6)))
    (when (and (>= wh 3) (plusp inner-w))
      (when (or allow-outside-p
                (and (<= 1 ly (- wh 2))
                     (<= 2 lx (- ww 2))))
        (let* ((items (input-state-items state))
               (vs (max 0 (or (input-state-view-start state) 0))))
          (when allow-outside-p
            (cond
              ((and (< lx 4) (plusp vs))
               (decf vs)
               (setf (input-state-view-start state) vs))
              ((>= lx (+ 4 inner-w))
               (let ((total-w (input-index->column items (length items))))
                 (when (< (+ vs inner-w) (1+ total-w))
                   (incf vs)
                   (setf (input-state-view-start state) vs))))))
          (let* ((rel-x (min inner-w (max 0 (- lx 4))))
                 (vcol (+ vs rel-x)))
            (input-column->index items vcol)))))))

(defun input-mouse-press (modal ev)
  "Place cursor at clicked position in Input MODAL and prime drag selection."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when (and state win (typep ev 'crt:mouse-event))
      (reset-input-completion state)
      (input-clear-selection-state state)
      (let ((idx (input-screen->item-index state win
                                           (crt:position-y ev)
                                           (crt:position-x ev)
                                           :allow-outside-p nil)))
        (when idx
          (input-set-cursor-index state idx)
          (setf (input-state-drag-anchor state) idx))))))

(defun input-mouse-drag (modal ev)
  "Update highlighted text selection while dragging inside Input MODAL."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when (and state win (typep ev 'crt:mouse-event)
               (input-state-drag-anchor state))
      (let ((idx (input-screen->item-index state win
                                           (crt:position-y ev)
                                           (crt:position-x ev)
                                           :allow-outside-p t)))
        (when idx
          (let* ((anchor (input-state-drag-anchor state))
                 (n (length (input-state-items state))))
            (if (= idx anchor)
                (progn
                  (setf (input-state-sel-start state) nil
                        (input-state-sel-end state) nil)
                  (input-set-cursor-index state idx))
                (let* ((s (min anchor idx))
                       (e (min n (1+ (max anchor idx)))))
                  (setf (input-state-sel-start state) s
                        (input-state-sel-end state) e)
                  (input-set-cursor-index state (if (> idx anchor) e s))))))))))

(defun input-mouse-release (modal ev)
  "Finish drag selection in Input MODAL, leaving highlighted text selected for deletion or replacement."
  (declare (ignore ev))
  (let ((state (modal-data modal)))
    (when state
      (setf (input-state-drag-anchor state) nil))))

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
             "Delete selection, character, or paste pill before cursor")
  (add-modal-binding modal :delete
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (input-delete-forward m))
                     "Delete selection or character at cursor")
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
  (add-modal-binding modal :button-1-press
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (input-mouse-press m ev))
                     "Move cursor to click")
  (add-modal-binding modal :button-1-drag
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (input-mouse-drag m ev))
                     "Highlight input text")
  (add-modal-binding modal :button-1-release
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (input-mouse-release m ev))
                     nil)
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
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (unless (input-clear-selection m)
                         (handle-escape-interrupt modals)))
                     "Cancel selection, recall queued message, or interrupt"))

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
