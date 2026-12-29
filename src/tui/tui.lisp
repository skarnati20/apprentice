;;;; tui.lisp

(in-package :apprentice)


;;;; TUI Abstractions


(defvar *output-lock* (bt:make-lock "tui-output-lock"))
(defvar *tui-redraw-lock* (bt:make-lock "tui-redraw-lock"))
(defvar *tui-needs-redraw* nil)
(defvar *active-modals* nil)
(defparameter *tui-poll-interval-ms* 25
  "Input polling timeout in milliseconds used by the main TUI event loop.")

(defun request-tui-redraw ()
  (bt:with-lock-held (*tui-redraw-lock*)
    (setf *tui-needs-redraw* t)))

(defun consume-tui-redraw ()
  (bt:with-lock-held (*tui-redraw-lock*)
    (prog1 *tui-needs-redraw*
      (setf *tui-needs-redraw* nil))))

(declaim (ftype function
                make-input-state
                input-insert-char
                input-insert-paste
                create-input-modal
                create-output-modal
                create-status-modal
                stop-current-processing))


;; Layout & Drawing Helpers


(defparameter *tui-layout-modes*
  '(:even-horizontal :even-vertical :main-vertical :main-horizontal :tiled :single)
  "Tmux-style window layout configurations cycled with C-w.")

(defun compute-layout (sh sw)
  "Compute (values output-geom input-geom status-geom), each as (y x h w),
   fitting strictly inside SH x SW."
  (let* ((sh (max 1 (or sh 1)))
         (sw (max 1 (or sw 1)))
         (status-h 1)
         (input-h 1)
         (output-h 1))
    (cond
      ((>= sh 9)
       (setf status-h 3
             input-h 3
             output-h (- sh 6)))
      ((>= sh 3)
       (setf status-h (min 3 (max 1 (floor sh 3)))
             input-h (min 3 (max 1 (floor (- sh status-h) 2)))
             output-h (- sh status-h input-h)))
      (t
       (setf output-h sh
             input-h sh
             status-h sh)))
    (let ((out-y 0)
          (in-y (if (>= sh 3) output-h 0))
          (st-y (if (>= sh 3) (+ output-h input-h) 0)))
      (values (list out-y 0 output-h sw)
              (list in-y 0 input-h sw)
              (list st-y 0 status-h sw)))))

(defun split-span (total count idx)
  "Partition integer TOTAL into COUNT contiguous spans and return (values offset size) for IDX."
  (if (<= count 1)
      (values 0 (max 1 total))
      (multiple-value-bind (base rem) (floor total count)
        (let* ((offset (+ (* idx base) (min idx rem)))
               (size (+ base (if (< idx rem) 1 0))))
          (values offset (max 1 size))))))

(defun clamp-geom-to-band (y x h w oy ox oh ow)
  "Clamp (Y X H W) strictly inside the band (OY OX OH OW)."
  (let* ((cy (min (+ oy (max 0 (1- oh))) (max oy y)))
         (cx (min (+ ox (max 0 (1- ow))) (max ox x)))
         (ch (max 1 (min h (- (+ oy oh) cy))))
         (cw (max 1 (min w (- (+ ox ow) cx)))))
    (list cy cx ch cw)))

(defun draw-box-outline (win title color-pair border-attr)
  "Draw a bordered rectangle around WIN with an optional TITLE, safely bounded to WIN's size."
  (let ((h (or (crt:height win) 0))
        (w (or (crt:width win) 0)))
    (when (and (>= h 2) (>= w 2))
      (crt:draw-rectangle win 0 0 h w :color-pair color-pair :attributes border-attr)
      (when (and title (>= w 5))
        (let* ((max-title (- w 4))
               (disp-title (if (> (length title) max-title)
                               (subseq title 0 max-title)
                               title)))
          (crt:add-string win disp-title :y 0 :x 2
                          :color-pair color-pair :attributes border-attr))))))


;; Modals


(defun make-modal-keymap (&optional (parent nil))
  (if parent
      (make-instance 'crt:keymap :parent parent)
      (make-instance 'crt:keymap)))

(defstruct modal
  id
  window
  (keymap (make-modal-keymap))
  (keybind-docs nil)
  (text-p nil)
  (activatable-p t)
  data
  render-fn
  geometry-fn)

(defun add-modal-binding (modal keybind fn &optional (description ""))
  (let ((keymap (modal-keymap modal)))
    (crt:bind keymap keybind fn)
    (setf (modal-keybind-docs modal)
          (append (modal-keybind-docs modal)
                  (list (list keybind (or description "")))))))

(defun find-modal (id modals)
  (find id modals :key #'modal-id))

(defun current-modal (modals)
  (first modals))


;; Workspace & Multi-Pane Output Management


(defstruct tui-workspace
  (output-ids nil)
  (active-output-id nil)
  (next-output-num 1)
  (layout-mode :even-horizontal)
  (input-states (make-hash-table :test #'eq))
  (sessions (make-hash-table :test #'eq)))

(defvar *tui-workspace* nil
  "Active multi-pane workspace state for the TUI.")

(defun make-output-modal-id (num)
  (intern (format nil "OUTPUT-~d" num) :keyword))

(defun output-modal-id-p (id)
  (and (keywordp id)
       (or (eq id :output)
           (let ((name (symbol-name id)))
             (and (> (length name) 7)
                  (string= name "OUTPUT-" :end1 7))))))

(defun output-modal-p (modal)
  (and (modal-p modal) (output-modal-id-p (modal-id modal))))

(defun output-modal-number (id)
  (cond
    ((eq id :output) 1)
    ((output-modal-id-p id)
     (or (ignore-errors (parse-integer (subseq (symbol-name id) 7))) 1))
    (t 1)))

(defun reset-workspace ()
  (setf *tui-workspace* (make-tui-workspace)))

(defun ensure-workspace ()
  (or *tui-workspace* (reset-workspace)))

(defun workspace-output-ids ()
  (when *tui-workspace*
    (tui-workspace-output-ids *tui-workspace*)))

(defun workspace-output-count ()
  (length (workspace-output-ids)))

(defun workspace-active-output-id ()
  (when *tui-workspace*
    (or (tui-workspace-active-output-id *tui-workspace*)
        (first (tui-workspace-output-ids *tui-workspace*)))))

(defun workspace-active-output-position ()
  (let ((ids (workspace-output-ids))
        (cur (workspace-active-output-id)))
    (or (and ids cur (position cur ids :test #'eq)) 0)))

(defun workspace-layout-mode ()
  (if *tui-workspace*
      (tui-workspace-layout-mode *tui-workspace*)
      :even-horizontal))

(defun workspace-layout-label (&optional (mode (workspace-layout-mode)))
  (string-downcase (symbol-name (or mode :even-horizontal))))

(defun workspace-input-state-for (output-id)
  "Return (creating if needed) the dedicated INPUT-STATE paired with OUTPUT-ID."
  (let* ((ws (ensure-workspace))
         (tbl (tui-workspace-input-states ws)))
    (or (gethash output-id tbl)
        (setf (gethash output-id tbl) (make-input-state)))))

(defun workspace-session-for (output-id &key initial-conversation)
  "Return (creating if needed) the dedicated CHAT-SESSION paired with OUTPUT-ID."
  (let* ((ws (ensure-workspace))
         (tbl (tui-workspace-sessions ws)))
    (or (gethash output-id tbl)
        (setf (gethash output-id tbl)
              (make-chat-session :id output-id
                                 :conversation (or initial-conversation
                                                   (make-conversation)))))))

(defun workspace-all-sessions ()
  (when *tui-workspace*
    (let ((out nil))
      (maphash (lambda (k v)
                 (declare (ignore k))
                 (when (chat-session-p v)
                   (push v out)))
               (tui-workspace-sessions *tui-workspace*))
      out)))

(defun sync-active-session-conversation ()
  "Persist current global *CONVERSATION* back into the active output pane's session."
  (let ((active-id (workspace-active-output-id)))
    (when (and active-id (boundp '*conversation*) *conversation*)
      (let ((sess (workspace-session-for active-id)))
        (setf (chat-session-conversation sess) *conversation*)))))

(defun resolve-output-modal (&optional modals output-id)
  "Find the target output modal in MODALS (or *active-modals*): explicit OUTPUT-ID, else active output pane, else any output."
  (let ((modal-list (or modals *active-modals*)))
    (cond
      ((modal-p modal-list)
       (when (output-modal-p modal-list) modal-list))
      ((not (listp modal-list)) nil)
      (output-id
       (find-modal output-id modal-list))
      (t
       (let ((active-id (workspace-active-output-id)))
         (or (and active-id (find-modal active-id modal-list))
             (find-modal :output modal-list)
             (find-if #'output-modal-p modal-list)))))))

(defun output-modal-visible-p (modal)
  "Return T if output MODAL should currently be rendered on screen."
  (if (not (output-modal-p modal))
      t
      (let ((mode (workspace-layout-mode))
            (active-id (workspace-active-output-id)))
        (or (not (eq mode :single))
            (null active-id)
            (eq (modal-id modal) active-id)))))

(defun modal-visible-p (modal)
  (and (modal-p modal)
       (or (not (output-modal-p modal))
           (output-modal-visible-p modal))))

(defun available-layout-modes (&optional (pane-count (workspace-output-count)))
  "Return the list of distinct tmux-style layout modes for PANE-COUNT output windows."
  (if (<= pane-count 2)
      '(:even-horizontal :even-vertical :main-vertical :main-horizontal :single)
      *tui-layout-modes*))

(defun compute-output-pane-geometry (sh sw output-id)
  "Compute (y x h w) for OUTPUT-ID within the output band of SH x SW according to layout mode."
  (destructuring-bind (oy ox oh ow) (nth-value 0 (compute-layout sh sw))
    (let* ((ids (workspace-output-ids))
           (n (length ids))
           (idx (or (position output-id ids :test #'eq) 0))
           (mode (workspace-layout-mode)))
      (cond
        ((or (<= n 1) (eq mode :single))
         (list oy ox oh ow))
        ((eq mode :even-horizontal)
         (multiple-value-bind (dx pw) (split-span ow n idx)
           (clamp-geom-to-band oy (+ ox dx) oh pw oy ox oh ow)))
        ((eq mode :even-vertical)
         (multiple-value-bind (dy ph) (split-span oh n idx)
           (clamp-geom-to-band (+ oy dy) ox ph ow oy ox oh ow)))
        ((eq mode :main-vertical)
         (let* ((main-w (if (>= ow 2)
                            (max 1 (min (1- ow) (round (* ow 60) 100)))
                            ow))
                (side-w (max 1 (- ow main-w))))
           (if (zerop idx)
               (clamp-geom-to-band oy ox oh main-w oy ox oh ow)
               (multiple-value-bind (dy ph) (split-span oh (1- n) (1- idx))
                 (clamp-geom-to-band (+ oy dy) (+ ox main-w) ph side-w oy ox oh ow)))))
        ((eq mode :main-horizontal)
         (let* ((main-h (if (>= oh 2)
                            (max 1 (min (1- oh) (round (* oh 60) 100)))
                            oh))
                (side-h (max 1 (- oh main-h))))
           (if (zerop idx)
               (clamp-geom-to-band oy ox main-h ow oy ox oh ow)
               (multiple-value-bind (dx pw) (split-span ow (1- n) (1- idx))
                 (clamp-geom-to-band (+ oy main-h) (+ ox dx) side-h pw oy ox oh ow)))))
        ((eq mode :tiled)
         (let* ((cols (max 1 (ceiling (sqrt n))))
                (rows (max 1 (ceiling n cols)))
                (row (floor idx cols))
                (col (mod idx cols))
                (row-count (if (= row (1- rows))
                               (max 1 (- n (* row cols)))
                               cols)))
           (multiple-value-bind (dy ph) (split-span oh rows row)
             (multiple-value-bind (dx pw) (split-span ow row-count col)
               (clamp-geom-to-band (+ oy dy) (+ ox dx) ph pw oy ox oh ow)))))
        (t
         (list oy ox oh ow))))))

(defun activate-output-target (output-id modals)
  "Pair the :input modal and global *CONVERSATION*/*CHAT-HISTORY* with OUTPUT-ID."
  (let ((ws (ensure-workspace)))
    (when (member output-id (tui-workspace-output-ids ws) :test #'eq)
      (sync-active-session-conversation)
      (setf (tui-workspace-active-output-id ws) output-id)
      (let ((in-modal (find-modal :input modals))
            (in-state (workspace-input-state-for output-id))
            (sess (workspace-session-for output-id)))
        (when in-modal
          (setf (modal-data in-modal) in-state))
        (let ((convo (session-conversation sess)))
          (setf *conversation* convo
                *chat-history* (conversation-chat-history convo)))
        (let ((out-modal (find-modal output-id modals)))
          (when (and out-modal (modal-window out-modal))
            (ignore-errors (crt:touch (modal-window out-modal))))))
      output-id)))

(defun switch-output-target (delta modals)
  "Move the :input modal's dedicated output target by DELTA (+1 / -1) across output panes."
  (let* ((ids (workspace-output-ids))
         (n (length ids)))
    (when (> n 1)
      (let* ((pos (workspace-active-output-position))
             (next-pos (mod (+ pos delta) n))
             (next-id (nth next-pos ids)))
        (activate-output-target next-id modals)))))


(defun push-modal (modal modals)
  (cons modal modals))

(defun pop-modal (modals)
  (when modals
    (let ((top (car modals))
          (rest (cdr modals)))
      (when (and top (modal-window top))
        (ignore-errors (close (modal-window top))))
      (dolist (m rest)
        (when (and m (modal-window m) (modal-visible-p m))
          (ignore-errors (crt:touch (modal-window m)))))
      rest)))

(defun switch-modal-to (id modals)
  (let ((target (find-modal id modals)))
    (if (and target (modal-activatable-p target) (modal-visible-p target))
        (cons target (remove target modals))
        modals)))

(defun cycle-modal (modals)
  (if (or (null modals) (null (cdr modals)))
      modals
      (let ((rotated (append (cdr modals) (list (car modals)))))
        (loop repeat (length rotated)
              until (and (modal-activatable-p (car rotated))
                         (modal-visible-p (car rotated)))
              do (setf rotated (append (cdr rotated) (list (car rotated)))))
        rotated)))

(defun close-modals (modals)
  (dolist (m modals)
    (when (and m (modal-window m))
      (ignore-errors (close (modal-window m))))))

(defun resize-window-safely (win y x h w)
  "Safely resize and reposition WIN to (Y X H W) without failing ncurses bounds checks."
  (let ((h (max 1 h))
        (w (max 1 w))
        (y (max 0 y))
        (x (max 0 x)))
    (crt:resize win 1 1)
    (crt:move-window win y x)
    (setf (crt:geometry win) (list y x h w))))

(defun resize-modals (scr modals)
  "Adapt all modal windows to the current screen size and active layout configuration."
  (let ((sh (max 1 (or (crt:height scr) 1)))
        (sw (max 1 (or (crt:width scr) 1))))
    (bt:with-lock-held (*output-lock*)
      (dolist (modal modals)
        (let ((win (modal-window modal))
              (gfn (modal-geometry-fn modal)))
          (when (and win gfn (open-stream-p win))
            (destructuring-bind (y x h w) (funcall gfn sh sw)
              (resize-window-safely win y x h w)
              (when (modal-visible-p modal)
                (crt:touch win)))))))))

(defun redraw-modals (scr modals)
  (let ((active (current-modal modals)))
    ;; Render inactive visible modals from bottom to top so popups stay on top
    (dolist (modal (reverse modals))
      (when (and (modal-render-fn modal)
                 (not (eq modal active))
                 (modal-visible-p modal))
        (funcall (modal-render-fn modal) modal scr modals)))
    ;; Render active modal last so curses leaves cursor in active window
    (when (and active (modal-render-fn active) (modal-visible-p active))
      (funcall (modal-render-fn active) active scr modals))
    ;; Show cursor only if the active modal is an editing/text pane
    (when (and scr (fboundp 'crt:cursor-visible-p))
      (let ((want-visible (if (and active (modal-text-p active)) t nil)))
        (ignore-errors
          (unless (eq (crt:cursor-visible-p scr) want-visible)
            (setf (crt:cursor-visible-p scr) want-visible)))))
    ;; Atomically flush all marked updates to the screen
    (ignore-errors (crt:refresh-marked))))


(defun insert-output-modal (new-modal modals)
  "Insert NEW-MODAL right after the last existing output modal (or before :status)."
  (let ((last-out-pos (position-if #'output-modal-p modals :from-end t)))
    (if last-out-pos
        (append (subseq modals 0 (1+ last-out-pos))
                (list new-modal)
                (subseq modals (1+ last-out-pos)))
        (let ((st-pos (position :status modals :key #'modal-id)))
          (if st-pos
              (append (subseq modals 0 st-pos)
                      (list new-modal)
                      (subseq modals st-pos))
              (append modals (list new-modal)))))))

(defun spawn-new-output-modal (scr modals)
  "Create a new output window with its own dedicated input buffer & conversation,
   re-layout all panes, and target the new output window."
  (let* ((ws (ensure-workspace))
         (num (tui-workspace-next-output-num ws))
         (id (make-output-modal-id num))
         (sh (max 1 (or (crt:height scr) 1)))
         (sw (max 1 (or (crt:width scr) 1))))
    (sync-active-session-conversation)
    (incf (tui-workspace-next-output-num ws))
    (setf (tui-workspace-output-ids ws)
          (append (tui-workspace-output-ids ws) (list id)))
    (workspace-input-state-for id)
    (workspace-session-for id)
    (destructuring-bind (oy ox oh ow) (compute-output-pane-geometry sh sw id)
      (let* ((new-modal (create-output-modal oh ow oy ox id))
             (updated (insert-output-modal new-modal modals)))
        (activate-output-target id updated)
        (resize-modals scr updated)
        updated))))

(defun close-active-output-modal (scr modals)
  "Close the active output window (when more than one exists), stopping its chat session."
  (let* ((ws (ensure-workspace))
         (ids (tui-workspace-output-ids ws))
         (active-id (workspace-active-output-id)))
    (if (or (<= (length ids) 1) (null active-id))
        modals
        (let* ((pos (or (position active-id ids :test #'eq) 0))
               (remaining-ids (remove active-id ids :test #'eq))
               (next-id (nth (min pos (1- (length remaining-ids))) remaining-ids))
               (target-modal (find-modal active-id modals))
               (sess (gethash active-id (tui-workspace-sessions ws))))
          (when sess (stop-chat-session sess))
          (remhash active-id (tui-workspace-sessions ws))
          (remhash active-id (tui-workspace-input-states ws))
          (setf (tui-workspace-output-ids ws) remaining-ids)
          (when (and target-modal (modal-window target-modal))
            (ignore-errors (close (modal-window target-modal))))
          (let ((updated (remove target-modal modals)))
            (activate-output-target next-id updated)
            (let ((cur (current-modal updated)))
              (when (or (null cur)
                        (not (modal-activatable-p cur))
                        (not (modal-visible-p cur)))
                (if (find-modal :input updated)
                    (setf updated (switch-modal-to :input updated))
                    (let ((first-act (find-if (lambda (m)
                                                (and (modal-activatable-p m)
                                                     (modal-visible-p m)))
                                              updated)))
                      (when first-act
                        (setf updated (switch-modal-to (modal-id first-act) updated)))))))
            (resize-modals scr updated)
            updated)))))

(defun set-workspace-layout (mode scr modals)
  "Set workspace layout configuration to MODE and re-layout all panes."
  (let ((ws (ensure-workspace)))
    (when (member mode *tui-layout-modes* :test #'eq)
      (setf (tui-workspace-layout-mode ws) mode)
      (when (and (eq mode :single) (output-modal-p (current-modal modals)))
        (activate-output-target (modal-id (current-modal modals)) modals))
      (when scr
        (resize-modals scr modals))
      mode)))

(defun cycle-workspace-layout (scr modals)
  "Cycle through tmux-style window layout configurations (C-w)."
  (let* ((ws (ensure-workspace))
         (modes (available-layout-modes (workspace-output-count)))
         (cur (tui-workspace-layout-mode ws))
         (pos (position cur modes :test #'eq))
         (next-mode (if pos
                        (nth (mod (1+ pos) (length modes)) modes)
                        (first modes))))
    (set-workspace-layout next-mode scr modals)))


;; Orchestration


(defparameter *pending-keymap* nil)

(defun key-named-p (key name)
  (or (eq key name)
      (and (crt:key-p key)
           (eq (crt:key-name key) name))))

(defun resize-key-p (key)
  (key-named-p key :resize))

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

(defun read-bracketed-paste (win)
  "Read characters from WIN until :paste-end arrives, normalizing CR/CRLF to LF."
  (with-output-to-string (out)
    (let ((prev-cr nil)
          (orig-blocking (ignore-errors (crt:input-blocking win))))
      (unwind-protect
          (progn
            (ignore-errors (setf (crt:input-blocking win) t))
            (loop for ev = (crt:get-wide-event win)
                  for k = (and ev (if (typep ev 'crt:event) (crt:event-key ev) ev))
                  while k
                  until (key-named-p k :paste-end)
                  do (cond
                       ((characterp k)
                        (cond
                          ((char= k #\Return)
                           (write-char #\Newline out)
                           (setf prev-cr t))
                          ((char= k #\Newline)
                           (unless prev-cr
                             (write-char #\Newline out))
                           (setf prev-cr nil))
                          ((or (graphic-char-p k) (char= k #\Tab))
                           (write-char k out)
                           (setf prev-cr nil))
                          (t
                           (setf prev-cr nil))))
                       ((or (key-named-p k :enter) (key-named-p k :return))
                        (write-char #\Newline out)
                        (setf prev-cr nil))
                       (t
                        (setf prev-cr nil)))))
        (ignore-errors
          (setf (crt:input-blocking win) (or orig-blocking *tui-poll-interval-ms*)))))))

(defun find-handler-for-key (keymap key)
  (let* ((target-map (or *pending-keymap* keymap))
         (key-spec (if (keywordp key) (crt:make-key :name key) key))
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

(defun dispatch-event (scr active modals)
  "Poll for a single input event on ACTIVE's window and dispatch it.
   Returns (values action handled-p) where HANDLED-P is T when an event was processed."
  (let* ((win (modal-window active))
         (target-win (if (and win (open-stream-p win)) win scr)))
    (unless (numberp (crt:input-blocking target-win))
      (setf (crt:input-blocking target-win) *tui-poll-interval-ms*))
    (let* ((ev (crt:get-wide-event target-win))
           (key (and ev (if (typep ev 'crt:event) (crt:event-key ev) ev))))
      (if (null key)
          (values nil nil)
          (cond
            ((resize-key-p key)
             (resize-modals scr modals)
             (values nil t))
            ((key-named-p key :paste-start)
             (let ((pasted (read-bracketed-paste target-win)))
               (when (and (eq (modal-id active) :input)
                          (plusp (length pasted)))
                 (input-insert-paste active pasted)))
             (values nil t))
            (t
             (let ((handler (find-handler-for-key (modal-keymap active) key)))
               (cond
                 ((eq handler :prefix)
                  (values nil nil))
                 (handler
                  (values (funcall handler active modals) t))
                 ((and (eq (modal-id active) :input)
                       (characterp key)
                       (graphic-char-p key))
                  (input-insert-char active key)
                  (values nil t))
                 (t
                  (values nil nil))))))))))

(defun run-loop (scr modals)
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
                       ((eq action :new-output-window)
                        (setf modals (spawn-new-output-modal scr modals)))
                       ((eq action :close-output-window)
                        (setf modals (close-active-output-modal scr modals)))
                       ((eq action :cycle-layout)
                        (cycle-workspace-layout scr modals))
                       ((eq action :prev-output-target)
                        (switch-output-target -1 modals))
                       ((eq action :next-output-target)
                        (switch-output-target 1 modals))
                       ((and (consp action) (eq (car action) :set-layout))
                        (set-workspace-layout (second action) scr modals))
                       ((and (consp action) (eq (car action) :push-modal))
                        (let ((new-modal (funcall (second action) scr modals)))
                          (when new-modal
                            (if (find-modal (modal-id new-modal) modals)
                                (when (modal-window new-modal)
                                  (ignore-errors (close (modal-window new-modal))))
                                (setf modals (push-modal new-modal modals))))))
                       ((consp action)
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
    (disable-bracketed-paste)
    (ignore-errors (crt:set-mouse-event nil))
    (stop-current-processing modals)
    (close-modals modals)))


;;;; Current TUI Configuration


(defparameter *global-keymap* (make-instance 'crt:keymap))

(defun set-global-keymap ()
  (setf (crt:bindings *global-keymap*) nil))

(set-global-keymap)


;;;; Main Entrypoint


(defun init-modals (scr)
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
                   (in-modal (create-input-modal in-h in-w in-y in-x))
                   (status-modal (create-status-modal st-h st-w st-y st-x)))
              (setf (gethash first-id (tui-workspace-input-states ws))
                    (modal-data in-modal))
              (list in-modal out-modal status-modal))))))))

(defun start-tui ()
  (crt:with-screen (scr :input-echoing nil
                        :cursor-visible t
                        :enable-colors t)
    (ignore-errors (crt:set-mouse-event nil))
    (enable-bracketed-paste)
    (run-loop scr (init-modals scr))))
