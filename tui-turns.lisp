;;;; tui-turns.lisp

(in-package :apprentice)


;;;; Turn Detail Viewer Modal


(defstruct turn-detail-state
  (index 0)
  (turn nil)
  (scroll-offset 0))

(defun wrap-text-line (line max-w)
  "Wrap a single LINE into a list of strings each at most MAX-W characters wide."
  (let ((len (length line)))
    (cond
      ((<= max-w 0) (list ""))
      ((<= len max-w) (list line))
      (t
       (let ((out nil)
             (pos 0))
         (loop while (< pos len) do
           (let ((end (min len (+ pos max-w))))
             (when (< end len)
               (let ((sp (position #\Space line :start pos :end end :from-end t)))
                 (when (and sp (> sp pos))
                   (setf end sp))))
             (push (subseq line pos end) out)
             (setf pos end)
             (when (and (< pos len) (char= (char line pos) #\Space))
               (incf pos))))
         (nreverse out))))))

(defun build-turn-detail-lines (idx turn max-w)
  "Format TURN at index IDX into a list of (text attrs fg) display lines wrapped to MAX-W."
  (let ((lines nil))
    (labels ((add-line (text &optional attrs fg)
               (dolist (part (uiop:split-string (or text "") :separator '(#\Newline)))
                 (let ((clean (string-right-trim '(#\Return) part)))
                   (dolist (wrapped (wrap-text-line clean max-w))
                     (push (list wrapped attrs fg) lines)))))
             (add-blank ()
               (push (list "" nil nil) lines)))
      ;; Metadata header
      (let* ((role (string-downcase (symbol-name (or (turn-role turn) :unknown))))
             (stop (when (turn-stop turn)
                     (string-downcase (symbol-name (turn-stop turn)))))
             (u (turn-usage turn))
             (usage-str (when u
                          (format nil "~a in / ~a out~@[ (~a cached)~]~@[ (~a reasoning)~]"
                                  (format-token-count (usage-input-tokens u))
                                  (format-token-count (usage-output-tokens u))
                                  (and (plusp (usage-cached-tokens u))
                                       (format-token-count (usage-cached-tokens u)))
                                  (and (plusp (usage-reasoning-tokens u))
                                       (format-token-count (usage-reasoning-tokens u)))))))
        (add-line (format nil "Turn #~d | Role: ~a~@[ | Stop: ~a~]" idx role stop)
                  '(:bold) :cyan)
        (when usage-str
          (add-line (format nil "Tokens: ~a" usage-str) '(:dim) :yellow))
        (add-line (make-string (min max-w 60) :initial-element #\─) '(:dim) :white))

      ;; Thinking
      (when (and (turn-thinking turn) (plusp (length (turn-thinking turn))))
        (add-blank)
        (add-line "[Thinking]" '(:bold) :yellow)
        (add-line (turn-thinking turn) '(:dim) :white))

      ;; Text content
      (when (and (turn-text turn) (plusp (length (turn-text turn))))
        (add-blank)
        (add-line "[Text]" '(:bold) :cyan)
        (add-line (turn-text turn) nil :white))

      ;; Tool calls
      (when (turn-calls turn)
        (add-blank)
        (add-line (format nil "[Tool Calls (~d)]" (length (turn-calls turn))) '(:bold) :yellow)
        (dolist (c (turn-calls turn))
          (add-line (format nil "→ ~a~@[ (id: ~a)~]" (tool-call-name c) (tool-call-id c))
                    '(:bold) :yellow)
          (let ((args-str (let ((*print-pretty* t))
                            (format nil "  ~s" (tool-call-args c)))))
            (add-line args-str '(:dim) :white))))

      ;; Tool results
      (when (turn-results turn)
        (add-blank)
        (add-line (format nil "[Tool Results (~d)]" (length (turn-results turn))) '(:bold) :green)
        (dolist (r (turn-results turn))
          (destructuring-bind (id name output) r
            (add-line (format nil "← ~a~@[ (id: ~a)~]" name id) '(:bold) :green)
            (add-line (if (stringp output) output (format nil "~a" output))
                      nil :white)
            (add-blank)))))

    (nreverse lines)))

(defun turn-detail-visible-rows (win)
  (let ((h (or (crt:height win) 0)))
    (max 1 (- h 4))))

(defun render-turn-detail-window (win state active-p)
  (when (and win (open-stream-p win))
    (bt:with-lock-held (*output-lock*)
      (crt:clear win)
      (let* ((h (or (crt:height win) 0))
             (w (or (crt:width win) 0))
             (inner-w (max 1 (- w 4)))
             (vis (turn-detail-visible-rows win))
             (color-pair (if active-p '(:cyan :black) '(:white :black)))
             (border-attr (if active-p '(:bold) '(:dim)))
             (lines (build-turn-detail-lines (turn-detail-state-index state)
                                             (turn-detail-state-turn state)
                                             inner-w))
             (n (length lines))
             (max-off (max 0 (- n vis)))
             (off (min (max 0 (turn-detail-state-scroll-offset state)) max-off))
             (end (min n (+ off vis))))
        (setf (turn-detail-state-scroll-offset state) off)
        (when (and (>= h 4) (plusp inner-w))
          (loop for idx from off below end
                for y from 1 do
                  (destructuring-bind (text attrs fg) (nth idx lines)
                    (when (plusp (length text))
                      (let ((disp (if (> (length text) inner-w)
                                      (subseq text 0 inner-w)
                                      text)))
                        (crt:add-string win disp
                                        :y y :x 2
                                        :attributes attrs
                                        :fgcolor fg)))))
          ;; Footer
          (let* ((range-str (if (plusp n)
                                (format nil "~d-~d/~d" (1+ off) end n)
                                "0/0"))
                 (footer (format nil "Up/Down: scroll | q: back   [~a]" range-str))
                 (disp (if (> (length footer) inner-w)
                           (subseq footer 0 inner-w)
                           footer)))
            (crt:add-string win disp
                            :y (- h 2) :x 2
                            :attributes '(:dim)
                            :fgcolor :white)))
        (let ((title (format nil " Turn #~d " (turn-detail-state-index state))))
          (draw-box-outline win title color-pair border-attr))
        (crt:mark-for-refresh win)))))

(defun turn-detail-scroll (modal delta)
  (let ((state (modal-data modal))
        (win (modal-window modal)))
    (when (and state win)
      (incf (turn-detail-state-scroll-offset state) delta)
      (when (< (turn-detail-state-scroll-offset state) 0)
        (setf (turn-detail-state-scroll-offset state) 0)))))

(defun set-turn-detail-bindings (modal)
  (add-modal-binding modal :up
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m -1))
                     "Scroll up one line")
  (add-modal-binding modal :down
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m 1))
                     "Scroll down one line")
  (add-modal-binding modal #\k
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m -1))
                     "Scroll up one line")
  (add-modal-binding modal #\j
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m 1))
                     "Scroll down one line")
  (add-modal-binding modal :page-up
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m (- (turn-detail-visible-rows (modal-window m)))))
                     "Scroll up one page")
  (add-modal-binding modal :page-down
                     (lambda (m modals &rest args)
                       (declare (ignore modals args))
                       (turn-detail-scroll m (turn-detail-visible-rows (modal-window m))))
                     "Scroll down one page")
  (add-modal-binding modal #\q
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Back to turns list")
  (add-modal-binding modal #\Q
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Back to turns list")
  (add-modal-binding modal :escape
                     (lambda (m modals &rest args)
                       (declare (ignore m args))
                       (throw 'modal-action (pop-modal modals)))
                     "Back to turns list"))

(defun create-turn-detail-modal (scr idx turn)
  "Create a scrollable popup modal showing the full details of TURN at index IDX."
  (let* ((sh (max 1 (or (and scr (crt:height scr)) 24)))
         (sw (max 1 (or (and scr (crt:width scr)) 80))))
    (destructuring-bind (y x h w) (compute-help-layout sh sw)
      (let* ((win (make-instance 'crt:window
                                 :height h
                                 :width w
                                 :position (list y x)
                                 :enable-function-keys t
                                 :enable-scrolling nil
                                 :input-blocking *tui-poll-interval-ms*))
             (state (make-turn-detail-state :index idx :turn turn))
             (modal (make-modal
                     :id :turn-detail
                     :window win
                     :text-p nil
                     :activatable-p t
                     :data state
                     :geometry-fn #'compute-help-layout
                     :render-fn (lambda (m s &optional modals)
                                  (declare (ignore s))
                                  (let ((w (modal-window m))
                                        (st (modal-data m))
                                        (active-p (eq m (current-modal (or modals *active-modals*)))))
                                    (when (and w st)
                                      (render-turn-detail-window w st active-p)))))))
        (set-turn-detail-bindings modal)
        modal))))


;;;; Turns List Modal


(defun build-turn-list-entries (history &optional indices)
  "Build list modal entries (label tag preview (idx . turn)) from HISTORY."
  (let* ((n (length history))
         (idxs (or indices (loop for i below n collect i))))
    (loop for i in idxs
          for turn = (nth i history)
          when turn
            collect (let* ((role (string-downcase (symbol-name (or (turn-role turn) :unknown))))
                           (label (format nil "#~d ~a" i role))
                           (u (turn-usage turn))
                           (tag (cond
                                  ((turn-calls turn)
                                   (format nil "[~{~a~^,~}]"
                                           (mapcar #'tool-call-name (turn-calls turn))))
                                  (u
                                   (format nil "~a tok"
                                           (format-token-count (+ (usage-input-tokens u)
                                                                  (usage-output-tokens u)))))
                                  (t "")))
                           (preview (ellipsize (one-line (turn-body turn)) *preview-limit*)))
                      (list label tag preview (cons i turn))))))

(defun create-turns-modal (scr &optional modals indices)
  "Create a navigable popup modal listing conversation turns.
   Pressing Enter on a turn pushes a Turn Detail modal on top so pressing q returns here."
  (declare (ignore modals))
  (let* ((history (conversation-chat-history (ensure-conversation)))
         (entries (build-turn-list-entries history indices)))
    (create-list-modal scr
                       :id :turns
                       :title " Turns "
                       :entries entries
                       :initial-selected (max 0 (1- (length entries)))
                       :close-on-select nil
                       :select-hint "Enter: view"
                       :on-select (lambda (pair cur-modals)
                                    (declare (ignore cur-modals))
                                    (let ((idx (car pair))
                                          (turn (cdr pair)))
                                      (throw 'modal-action
                                        (list :push-modal
                                              (lambda (s ms)
                                                (declare (ignore ms))
                                                (create-turn-detail-modal s idx turn)))))))))
