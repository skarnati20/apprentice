;;;; tui-help.lisp

(in-package :apprentice)


;;;; Reusable List / Selector Popup Modal & Help Modal


(defun build-help-entries (&optional (commands *commands*))
  "Build (label args help) entries dynamically from registered COMMANDS."
  (loop for cmd in (sort (copy-list commands) #'string< :key #'command-name)
        collect (list (format nil "/~a" (command-name cmd))
                      (or (command-args cmd) "")
                      (or (command-help cmd) ""))))

(defstruct help-state
  (title " Help ")
  (entries nil)
  (selected 0)
  (scroll-offset 0)
  (on-select nil)
  (close-on-select t)
  (select-hint "Enter: select"))

(defun compute-help-layout (sh sw)
  "Compute centered popup geometry (y x h w) for a full-size list modal."
  (let* ((sh (max 1 (or sh 1)))
         (sw (max 1 (or sw 1)))
         (h (max 3 (min (- sh 2) (max 10 (floor (* sh 75) 100)))))
         (w (max 10 (min (- sw 4) (max 56 (floor (* sw 85) 100)))))
         (h (min h sh))
         (w (min w sw))
         (y (max 0 (floor (- sh h) 2)))
         (x (max 0 (floor (- sw w) 2))))
    (list y x h w)))

(defun compute-compact-list-layout (sh sw item-count)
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

(defun help-visible-rows (win)
  "Number of rows visible inside the list modal (reserving border + footer)."
  (let ((h (or (crt:height win) 0)))
    (max 1 (- h 4))))

(defun help-clamp-selection (state win)
  (let* ((n (length (help-state-entries state)))
         (vis (help-visible-rows win))
         (sel (if (plusp n)
                  (min (max 0 (help-state-selected state)) (1- n))
                  0))
         (off (help-state-scroll-offset state)))
    (when (< sel off)
      (setf off sel))
    (when (>= sel (+ off vis))
      (setf off (1+ (- sel vis))))
    (setf off (min (max 0 off) (max 0 (- n vis))))
    (setf (help-state-selected state) sel
          (help-state-scroll-offset state) off)))

(defun render-help-window (win state active-p)
  (when (and win (open-stream-p win))
    (bt:with-lock-held (*output-lock*)
      (crt:clear win)
      (let* ((h (or (crt:height win) 0))
             (w (or (crt:width win) 0))
             (inner-w (max 0 (- w 4)))
             (entries (help-state-entries state))
             (n (length entries))
             (color-pair (if active-p '(:cyan :black) '(:white :black)))
             (border-attr (if active-p '(:bold) '(:dim))))
        (help-clamp-selection state win)
        (when (and (>= h 4) (plusp inner-w))
          (let* ((vis (help-visible-rows win))
                 (sel (help-state-selected state))
                 (off (help-state-scroll-offset state))
                 (end (min n (+ off vis)))
                 (sig-col-w (min 36 (max 16 (floor (* inner-w 45) 100)))))
            (loop for idx from off below end
                  for y from 1 do
                    (let* ((entry (nth idx entries))
                           (selected-p (= idx sel)))
                      (if (eq (first entry) :section)
                          ;; Section header row (e.g. "[Input]")
                          (let* ((label (format nil "[~a]" (second entry)))
                                 (disp (if (> (length label) inner-w)
                                           (subseq label 0 inner-w)
                                           label)))
                            (if selected-p
                                (let ((padded (if (< (length disp) inner-w)
                                                  (concatenate 'string
                                                               disp
                                                               (make-string (- inner-w (length disp))
                                                                            :initial-element #\Space))
                                                  disp)))
                                  (crt:add-string win padded
                                                  :y y :x 2
                                                  :attributes '(:bold :reverse)
                                                  :fgcolor :yellow))
                                (crt:add-string win disp
                                                :y y :x 2
                                                :attributes '(:bold)
                                                :fgcolor :yellow)))
                          (let* ((cmd (first entry))
                                 (args (or (second entry) ""))
                                 (desc (or (third entry) ""))
                                 (has-args (and (stringp args) (plusp (length args))))
                                 (sig (if has-args
                                          (format nil "~a ~a" cmd args)
                                          cmd))
                                 (sig-disp (if (> (length sig) sig-col-w)
                                               (subseq sig 0 sig-col-w)
                                               sig))
                                 (pad-len (max 1 (- (+ sig-col-w 2) (length sig-disp))))
                                 (desc-max (max 0 (- inner-w (length sig-disp) pad-len)))
                                 (desc-disp (if (> (length desc) desc-max)
                                                (subseq desc 0 desc-max)
                                                desc)))
                            (if selected-p
                                (let* ((full (format nil "~a~a~a"
                                                     sig-disp
                                                     (make-string pad-len :initial-element #\Space)
                                                     desc-disp))
                                       (padded (if (< (length full) inner-w)
                                                   (concatenate 'string
                                                                full
                                                                (make-string (- inner-w (length full))
                                                                             :initial-element #\Space))
                                                   (subseq full 0 inner-w))))
                                  (crt:add-string win padded
                                                  :y y :x 2
                                                  :attributes '(:bold :reverse)
                                                  :fgcolor :cyan))
                                (let ((cur-x 2)
                                      (sig-limit (+ 2 sig-col-w)))
                                  (let ((cmd-disp (if (> (length cmd) sig-col-w)
                                                      (subseq cmd 0 sig-col-w)
                                                      cmd)))
                                    (crt:add-string win cmd-disp
                                                    :y y :x cur-x
                                                    :attributes '(:bold)
                                                    :fgcolor :cyan)
                                    (incf cur-x (length cmd-disp)))
                                  (when (and has-args (< (1+ cur-x) sig-limit))
                                    (incf cur-x 1)
                                    (let* ((avail (- sig-limit cur-x))
                                           (args-disp (if (> (length args) avail)
                                                          (subseq args 0 avail)
                                                          args)))
                                      (crt:add-string win args-disp
                                                      :y y :x cur-x
                                                      :fgcolor :yellow)))
                                  (when (plusp (length desc-disp))
                                    (crt:add-string win desc-disp
                                                    :y y :x (+ 2 (length sig-disp) pad-len)
                                                    :fgcolor :white))))))))))
        ;; Footer hint row inside the bottom border
        (when (and (>= h 4) (plusp inner-w))
          (let* ((pos-str (if (plusp n)
                              (format nil "~d/~d" (1+ (help-state-selected state)) n)
                              "0/0"))
                 (hint (if (help-state-on-select state)
                           (format nil "Up/Down: navigate | ~a | q: close"
                                   (or (help-state-select-hint state) "Enter: select"))
                           "Up/Down: navigate | q: close"))
                 (footer (format nil "~a   [~a]" hint pos-str))
                 (disp (if (> (length footer) inner-w)
                           (subseq footer 0 inner-w)
                           footer)))
            (crt:add-string win disp
                            :y (- h 2) :x 2
                            :attributes '(:dim)
                            :fgcolor :white)))
        ;; Draw outline last so borders/corners remain crisp
        (draw-box-outline win (help-state-title state) color-pair border-attr)
        (crt:mark-for-refresh win)))))

(defun help-move-selection (modal delta)
  (let ((state (modal-data modal))
        (win (modal-window modal)))
    (when (and state win)
      (incf (help-state-selected state) delta)
      (help-clamp-selection state win))))

(defun list-modal-select (modal modals)
  "Invoke ON-SELECT on the currently highlighted entry.
   If CLOSE-ON-SELECT is true, pops MODAL first and refreshes status;
   otherwise keeps MODAL on the stack so ON-SELECT can push a child modal."
  (let* ((state (modal-data modal))
         (on-select (and state (help-state-on-select state)))
         (entries (and state (help-state-entries state)))
         (entry (and entries (nth (help-state-selected state) entries))))
    (when (and on-select entry (not (eq (first entry) :section)))
      (let ((val (if (>= (length entry) 4)
                     (fourth entry)
                     (first entry))))
        (if (help-state-close-on-select state)
            (let ((next-modals (pop-modal modals)))
              (funcall on-select val next-modals)
              (refresh-status-modal next-modals)
              (throw 'modal-action next-modals))
            (funcall on-select val modals))))))

(defun set-help-bindings (modal &key on-select)
  (add-modal-binding modal :up
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m -1))
                     "Move selection up")
  (add-modal-binding modal :down
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m 1))
                     "Move selection down")
  (add-modal-binding modal #\k
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m -1))
                     "Move selection up")
  (add-modal-binding modal #\j
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m 1))
                     "Move selection down")
  (add-modal-binding modal :page-up
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m (- (help-visible-rows (modal-window m)))))
                     "Scroll up one page")
  (add-modal-binding modal :page-down
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (help-move-selection m (help-visible-rows (modal-window m))))
                     "Scroll down one page")
  (when on-select
    (add-modal-binding modal #\newline
                       (lambda (m modals &rest args)
                         (declare (ignore args))
                         (list-modal-select m modals))
                       "Select highlighted item")
    (add-modal-binding modal #\return
                       (lambda (m modals &rest args)
                         (declare (ignore args))
                         (list-modal-select m modals))
                       "Select highlighted item"))
  (add-modal-binding modal #\q
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Close modal")
  (add-modal-binding modal #\Q
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Close modal")
  (add-modal-binding modal :escape
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Close modal"))

(defun create-list-modal (scr &key (id :list) (title " List ") entries
                                (initial-selected 0) on-select
                                (close-on-select t) (select-hint "Enter: select")
                                compact)
  "Create a centered, navigable popup modal displaying ENTRIES.
   When ON-SELECT is provided, pressing Enter invokes (ON-SELECT value next-modals)
   and closes the modal. When COMPACT is true, sizes the window snugly to ENTRIES."
  (let* ((sh (max 1 (or (and scr (crt:height scr)) 24)))
         (sw (max 1 (or (and scr (crt:width scr)) 80)))
         (count (length entries))
         (geom-fn (if compact
                      (lambda (h w) (compute-compact-list-layout h w count))
                      #'compute-help-layout)))
    (destructuring-bind (y x h w) (funcall geom-fn sh sw)
      (let* ((win (make-instance 'crt:window
                                 :height h
                                 :width w
                                 :position (list y x)
                                 :enable-function-keys t
                                 :enable-scrolling nil
                                 :input-blocking *tui-poll-interval-ms*))
             (state (make-help-state :title title
                                     :entries entries
                                     :selected (or initial-selected 0)
                                     :on-select on-select
                                     :close-on-select close-on-select
                                     :select-hint select-hint))
             (modal (make-modal
                     :id id
                     :window win
                     :text-p nil
                     :activatable-p t
                     :data state
                     :geometry-fn geom-fn
                     :render-fn (lambda (m s &optional modals)
                                  (declare (ignore s))
                                  (let ((w (modal-window m))
                                        (st (modal-data m))
                                        (active-p (eq m (current-modal (or modals *active-modals*)))))
                                    (when (and w st)
                                      (render-help-window w st active-p)))))))
        (help-clamp-selection state win)
        (set-help-bindings modal :on-select on-select)
        modal))))

(defun create-help-modal (scr &optional modals)
  (declare (ignore modals))
  (create-list-modal scr
                     :id :help
                     :title " Help "
                     :entries (build-help-entries)))
