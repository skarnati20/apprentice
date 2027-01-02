;;;; workspace.lisp

(in-package :apprentice)

(declaim (ftype function
                make-input-state
                create-output-modal
                request-tui-redraw))


;;;; Layout Geometry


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

(defun compute-popup-layout (sh sw)
  "Compute centered popup geometry (y x h w) for a full-size popup modal."
  (let* ((sh (max 1 (or sh 1)))
         (sw (max 1 (or sw 1)))
         (h (min sh (max 3 (min (- sh 2) (max 10 (floor (* sh 75) 100))))))
         (w (min sw (max 10 (min (- sw 4) (max 56 (floor (* sw 85) 100))))))
         (y (max 0 (floor (- sh h) 2)))
         (x (max 0 (floor (- sw w) 2))))
    (list y x h w)))

(defun compute-compact-popup-layout (sh sw item-count)
  "Compute snug centered popup geometry (y x h w) sized to fit ITEM-COUNT rows."
  (let* ((sh (max 1 (or sh 1)))
         (sw (max 1 (or sw 1)))
         (max-h (max 3 (min (- sh 2) (max 10 (floor (* sh 75) 100)))))
         (desired-h (+ (max 1 item-count) 4))
         (h (min sh (max 5 (min max-h desired-h))))
         (w (min sw (max 10 (min (- sw 4) (max 48 (floor (* sw 70) 100))))))
         (y (max 0 (floor (- sh h) 2)))
         (x (max 0 (floor (- sw w) 2))))
    (list y x h w)))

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


;;;; Multi-Pane Output Workspace


(defstruct tui-workspace
  (output-ids nil)
  (active-output-id nil)
  (next-output-num 1)
  (layout-mode :even-horizontal)
  (input-states (make-hash-table :test #'eq))
  (sessions (make-hash-table :test #'eq))
  (output-names (make-hash-table :test #'eq)))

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

(defun valid-window-name-p (name)
  "Return T if NAME is a non-empty single word containing no whitespace or control characters."
  (and (stringp name)
       (plusp (length name))
       (every (lambda (c)
                (and (graphic-char-p c)
                     (not (member c '(#\Space #\Tab #\Newline #\Return #\Page #\Vt)))))
              name)))

(defun workspace-output-name (output-id)
  "Return the custom name assigned to OUTPUT-ID, or NIL if unnamed."
  (when (and *tui-workspace* output-id)
    (gethash output-id (tui-workspace-output-names *tui-workspace*))))

(defun workspace-output-display-name (output-id)
  "Return the display label for OUTPUT-ID: its custom name if set,
   otherwise \"Output #N\" when multiple windows exist or \"Output\" when single."
  (or (workspace-output-name output-id)
      (if (> (workspace-output-count) 1)
          (format nil "Output #~d" (output-modal-number output-id))
          "Output")))

(defun rename-output-window (name &optional (output-id (workspace-active-output-id)))
  "Rename OUTPUT-ID (defaulting to the active output window) to single-word NAME.
   Signals an error if NAME is invalid or OUTPUT-ID is not an open output window."
  (unless (valid-window-name-p name)
    (error "Window name must be a single word with no spaces."))
  (let ((ws (ensure-workspace)))
    (unless (and output-id (member output-id (tui-workspace-output-ids ws) :test #'eq))
      (error "No active output window to rename."))
    (setf (gethash output-id (tui-workspace-output-names ws)) name)
    (when (fboundp 'request-tui-redraw)
      (request-tui-redraw))
    name))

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
          (remhash active-id (tui-workspace-output-names ws))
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


;;;; Workspace Action Handling


(defun handle-workspace-action (action scr modals)
  "Handle workspace-specific TUI loop actions. Returns (values new-modals handled-p)."
  (cond
    ((eq action :new-output-window)
     (values (spawn-new-output-modal scr modals) t))
    ((eq action :close-output-window)
     (values (close-active-output-modal scr modals) t))
    ((eq action :cycle-layout)
     (cycle-workspace-layout scr modals)
     (values modals t))
    ((eq action :prev-output-target)
     (switch-output-target -1 modals)
     (values modals t))
    ((eq action :next-output-target)
     (switch-output-target 1 modals)
     (values modals t))
    ((and (consp action) (eq (car action) :focus-modal))
     (let* ((target-id (second action))
            (target (find-modal target-id modals)))
       (when (and target (output-modal-p target))
         (activate-output-target target-id modals))
       (values (switch-modal-to target-id modals) t)))
    ((and (consp action) (eq (car action) :set-layout))
     (set-workspace-layout (second action) scr modals)
     (values modals t))
    (t
     (values modals nil))))
