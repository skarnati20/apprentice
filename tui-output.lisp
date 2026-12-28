;;;; tui-output.lisp

(in-package :apprentice)


;;;; Output Modal


(defstruct output-state
  (lines nil)
  (scroll-offset 0))

(defparameter *thinking-line*
  '(:thinking (("[Thinking...]" (:bold) :cyan))))

(defun thinking-line-p (line)
  (and (consp line) (eq (car line) :thinking)))

(defun queued-line-p (line)
  (and (consp line) (eq (car line) :queued)))

(defun make-queued-line (prompt)
  (list :queued prompt))

(defun un-queue-line (queued-line)
  "Promotes a (:queued prompt) into a normal active prompt line."
  (list (list (format nil "> ~a" (second queued-line)) nil nil)))

(defun commit-reply-to-lines (lines new-reply-lines)
  "Replaces the [Thinking...] line with NEW-REPLY-LINES.
   If there are queued lines following it, promotes the first queued line to normal text
   and places [Thinking...] after it."
  (let ((result nil)
        (thinking-seen nil)
        (promoted nil))
    (dolist (line lines)
      (cond
        ((thinking-line-p line)
         (setf thinking-seen t)
         (setf result (append result new-reply-lines)))
        ((and thinking-seen (not promoted) (queued-line-p line))
         (setf promoted t)
         (setf result (append result (list (un-queue-line line)
                                           (copy-tree *thinking-line*)))))
        (t
         (setf result (append result (list line))))))
    (unless thinking-seen
      (setf result (append result new-reply-lines)))
    result))

(defun parse-markdown-to-spans (text)
  "Parses markdown TEXT and returns a list of lines, where each line is a list of (text attrs fg) spans."
  (let ((all-lines nil)
        (current-line nil))
    (labels ((emit-span (str &key attrs fg)
               (when (and str (plusp (length str)))
                 (let ((parts (uiop:split-string str :separator '(#\Newline))))
                   (loop for (part . rest) on parts do
                     (when (plusp (length part))
                       (push (list part attrs fg) current-line))
                     (when rest
                       (push (nreverse current-line) all-lines)
                       (setf current-line nil))))))
             (emit-newline ()
               (push (nreverse current-line) all-lines)
               (setf current-line nil))
             (walk-tag (tag body attrs fg in-list)
               (cond
                 ((string= (symbol-name tag) "CODE-BLOCK")
                  (let ((lang (getf body :lang))
                        (content (getf body :content)))
                    (when (and lang (plusp (length lang)))
                      (emit-span (format nil "  [~a]" lang) :attrs '(:dim) :fg :white)
                      (emit-newline))
                    (dolist (line (uiop:split-string (or content "") :separator '(#\Newline)))
                      (emit-span (format nil "  ~a" line) :fg :green)
                      (emit-newline))
                    (emit-newline)))
                 (t
                  (case tag
                    (:heading
                     (let ((level (getf body :level 1))
                           (contents (getf body :contents)))
                       (emit-newline)
                       (emit-span (format nil "~a " (make-string (min (max level 1) 6) :initial-element #\#))
                                  :attrs '(:bold) :fg :cyan)
                       (walk contents '(:bold) :cyan in-list)
                       (emit-newline)
                       (emit-newline)))
                    (:paragraph
                     (walk body attrs fg in-list)
                     (unless in-list
                       (emit-newline)
                       (emit-newline)))
                    (:plain
                     (walk body attrs fg in-list)
                     (unless in-list
                       (emit-newline)))
                    (:strong
                     (walk body (adjoin :bold attrs) fg in-list))
                    (:emph
                     (walk body (adjoin :underline attrs) fg in-list))
                    (:code
                     (walk body attrs :yellow in-list))
                    (:verbatim
                     (dolist (line (uiop:split-string (or (first body) "") :separator '(#\Newline)))
                       (emit-span (format nil "  ~a" line) :fg :green)
                       (emit-newline))
                     (emit-newline))
                    (:bullet-list
                     (dolist (item body)
                       (emit-span "  • " :fg :cyan)
                       (walk (cdr item) attrs fg t)
                       (emit-newline))
                     (emit-newline))
                    (:counted-list
                     (loop for item in body
                           for i from 1 do
                             (emit-span (format nil "  ~d. " i) :fg :cyan)
                             (walk (cdr item) attrs fg t)
                             (emit-newline))
                     (emit-newline))
                    (:block-quote
                     (emit-span "│ " :attrs '(:dim) :fg :cyan)
                     (walk body (adjoin :dim attrs) fg in-list))
                    (:explicit-link
                     (walk (getf body :label) (adjoin :underline attrs) :blue in-list)
                     (when (getf body :source)
                       (emit-span (format nil " (~a)" (getf body :source)) :attrs '(:dim))))
                    (:image
                     (let ((inner (first body)))
                       (when (consp inner)
                         (walk (getf (cdr inner) :label) attrs fg in-list))))
                    (:horizontal-rule
                     (emit-span "────────────────────" :attrs '(:dim))
                     (emit-newline)
                     (emit-newline))
                    (:line-break
                     (emit-newline))
                    (otherwise
                     (walk body attrs fg in-list))))))
             (walk (node attrs fg in-list)
               (cond
                 ((null node) nil)
                 ((stringp node)
                  (emit-span node :attrs attrs :fg fg))
                 ((consp node)
                  (if (symbolp (car node))
                      (walk-tag (car node) (cdr node) attrs fg in-list)
                      (dolist (item node)
                        (walk item attrs fg in-list))))
                 (t
                  (emit-span (format nil "~a" node) :attrs attrs :fg fg)))))
      (handler-case
          (let ((nodes (parse-markdown (string text))))
            (walk nodes nil nil nil)
            (when current-line
              (push (nreverse current-line) all-lines))
            (let ((lines (nreverse all-lines)))
              (loop while (and lines (null (car (last lines))))
                    do (setf lines (butlast lines)))
              lines))
        (error ()
          (mapcar (lambda (l) (list (list l nil nil)))
                  (uiop:split-string (string text) :separator '(#\Newline))))))))

(defun render-styled-line (win line y start-x max-w)
  "Renders a line (string, tagged line, or list of (text attrs fg) spans) at row Y starting at START-X up to MAX-W."
  (cond
    ((null line) nil)
    ((thinking-line-p line)
     ;; Render the thinking spans
     (render-styled-line win (second line) y start-x max-w))
    ((queued-line-p line)
     ;; Render the queued prompt in dim grey directly from the prompt string
     (let* ((prompt (format nil "> ~a" (second line)))
            (truncated (if (> (length prompt) max-w) (subseq prompt 0 max-w) prompt)))
       (crt:add-string win truncated :y y :x start-x :attributes '(:dim) :fgcolor :white)))
    ((stringp line)
     (let ((truncated (if (> (length line) max-w) (subseq line 0 max-w) line)))
       (crt:add-string win truncated :y y :x start-x)))
    ((listp line)
     (let ((cur-x start-x)
           (limit (+ start-x max-w)))
       (dolist (span line)
         (when (< cur-x limit)
           (destructuring-bind (str attrs fg) span
             (let* ((avail (- limit cur-x))
                    (chunk (if (> (length str) avail) (subseq str 0 avail) str)))
               (when (plusp (length chunk))
                 (crt:add-string win chunk
                                 :y y :x cur-x
                                 :attributes attrs
                                 :fgcolor fg)
                 (incf cur-x (length chunk)))))))))))

(defun render-output-window (win state active-p)
  (when win
    (crt:clear win)
    (let* ((h (max 3 (or (crt:height win) 3)))
           (w (max 3 (or (crt:width win) 3)))
           (inner-h (max 1 (- h 2)))
           (inner-w (max 1 (- w 4)))
           (color-pair (if active-p '(:cyan :black) '(:white :black)))
           (border-attr (if active-p '(:bold) '(:dim))))
      ;; Draw colored outline
      (crt:draw-rectangle win 0 0 h w :color-pair color-pair :attributes border-attr)
      (crt:add-string win " Output " :y 0 :x 2 :color-pair color-pair :attributes border-attr)
      ;; Render content inside outline
      (let* ((lines (output-state-lines state))
             (n (length lines))
             (max-offset (max 0 (- n inner-h)))
             (offset (min (max 0 (output-state-scroll-offset state)) max-offset))
             (start-idx (if (<= n inner-h) 0 (max 0 (min (1- n) (- n inner-h offset)))))
             (end-idx (min n (+ start-idx inner-h)))
             (visible (if (and lines (<= 0 start-idx end-idx n))
                          (subseq lines start-idx end-idx)
                          nil)))
        (setf (output-state-scroll-offset state) offset)
        (loop for line in visible
              for y from 1 to inner-h do
                (render-styled-line win line y 2 inner-w)))
      (crt:refresh win))))

(defun add-modal-prompt (prompt modals)
  "Adds PROMPT to the output modal. If already thinking, adds as queued line.
   If not thinking, adds as normal prompt and adds [Thinking...]."
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (already-thinking (some #'thinking-line-p (output-state-lines state)))
             (new-line (if already-thinking
                           (make-queued-line prompt)
                           (list (list (format nil "> ~a" prompt) nil nil)))))
        (if already-thinking
            (setf (output-state-lines state)
                  (append (output-state-lines state) (list new-line)))
            (setf (output-state-lines state)
                  (append (output-state-lines state) (list new-line (copy-tree *thinking-line*)))))
        (setf (output-state-scroll-offset state) 0)
        (let ((win (modal-window out-modal))
              (active-p (eq out-modal (current-modal modals))))
          (when win
            (render-output-window win state active-p)))))))

(defun commit-modal-reply (reply modals)
  "Replaces [Thinking...] with the formatted reply, promoting the next queued line if any."
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (reply-lines (parse-markdown-to-spans (string reply))))
        (setf (output-state-lines state)
              (commit-reply-to-lines (output-state-lines state) reply-lines))
        (setf (output-state-scroll-offset state) 0)
        (let ((win (modal-window out-modal))
              (active-p (eq out-modal (current-modal modals))))
          (when win
            (render-output-window win state active-p)))))))

(defun add-modal-output (text modals &key (markdown t))
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (new-lines (if markdown
                            (parse-markdown-to-spans (string text))
                            (mapcar (lambda (l) (list (list l nil nil)))
                                    (uiop:split-string (string text) :separator '(#\Newline))))))
        (setf (output-state-lines state)
              (append (output-state-lines state) new-lines))
        (setf (output-state-scroll-offset state) 0)
        (let ((win (modal-window out-modal))
              (active-p (eq out-modal (current-modal modals))))
          (when win
            (render-output-window win state active-p)))))))

(defun clear-output-modal (modals)
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let ((state (modal-data out-modal))
            (win (modal-window out-modal))
            (active-p (eq out-modal (current-modal modals))))
        (setf (output-state-lines state) nil)
        (setf (output-state-scroll-offset state) 0)
        (when win
          (render-output-window win state active-p))))))

(defun scroll-output-up (modal modals &optional (n 1))
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (active-p (eq modal (current-modal modals))))
    (when (and state win)
      (incf (output-state-scroll-offset state) n)
      (render-output-window win state active-p))))

(defun scroll-output-down (modal modals &optional (n 1))
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (active-p (eq modal (current-modal modals))))
    (when (and state win)
      (decf (output-state-scroll-offset state) n)
      (when (< (output-state-scroll-offset state) 0)
        (setf (output-state-scroll-offset state) 0))
      (render-output-window win state active-p))))

(defun set-output-bindings (modal)
  (add-modal-binding modal :up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-up m modals 1)))
  (add-modal-binding modal :down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-down m modals 1)))
  (add-modal-binding modal #\k
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-up m modals 1)))
  (add-modal-binding modal #\j
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-down m modals 1)))
  (add-modal-binding modal :page-up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (- (crt:height win) 2)) 10)))
                         (scroll-output-up m modals step))))
  (add-modal-binding modal :page-down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (- (crt:height win) 2)) 10)))
                         (scroll-output-down m modals step))))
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
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal #\i
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal #\q
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal))))

(defun create-output-modal (h w &optional (y 0) (x 0))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :enable-scrolling t))
         (state (make-output-state))
         (modal (make-modal
                 :id :output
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
                                  (render-output-window w st active-p)))))))
    (set-output-bindings modal)
    modal))
