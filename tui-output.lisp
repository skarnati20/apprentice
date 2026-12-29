;;;; tui-output.lisp

(in-package :apprentice)


;;;; Output Modal


(defstruct output-state
  (lines nil)
  (scroll-offset 0)
  (last-stream-render 0))

(defparameter *thinking-line*
  '(:thinking (("[Thinking...]" (:bold) :cyan))))

(defparameter *stream-render-interval-ms* 40
  "Minimum interval in milliseconds between throttled markdown renders while streaming tokens.")

(defun thinking-line-p (line)
  (and (consp line) (eq (car line) :thinking)))

(defun streaming-line-p (line)
  (and (consp line) (eq (car line) :streaming)))

(defun active-reply-line-p (line)
  (or (thinking-line-p line) (streaming-line-p line)))

(defun make-streaming-line (&optional (text "") (spans nil))
  (list :streaming text spans))

(defun streaming-line-text (line)
  (or (second line) ""))

(defun streaming-line-spans (line)
  (third line))

(defun queued-line-p (line)
  (and (consp line) (eq (car line) :queued)))

(defun make-queued-line (prompt)
  (list :queued prompt))

(defun un-queue-line (queued-line)
  "Promotes a (:queued prompt) into a normal active prompt line."
  (list (list (format nil "> ~a" (second queued-line)) nil nil)))

(defun tool-call-line-p (line)
  (and (consp line) (eq (car line) :tool-call)))

(defun make-tool-call-line (name args result)
  (list :tool-call name args result))

(defun commit-reply-to-lines (lines new-reply-lines)
  "Replaces the active [Thinking...] or :streaming line with NEW-REPLY-LINES.
   If there are queued lines following it, promotes the first queued line to normal text
   and places [Thinking...] after it."
  (let ((result nil)
        (active-seen nil)
        (promoted nil))
    (dolist (line lines)
      (cond
        ((and (not active-seen) (active-reply-line-p line))
         (setf active-seen t)
         (setf result (append result new-reply-lines)))
        ((and active-seen (not promoted) (queued-line-p line))
         (setf promoted t)
         (setf result (append result (list (un-queue-line line)
                                           (copy-tree *thinking-line*)))))
        (t
         (setf result (append result (list line))))))
    (unless active-seen
      (setf result (append result new-reply-lines)))
    result))

(declaim (ftype function parse-markdown-to-spans))

(defun expand-tool-calls (items)
  "Given ITEMS (lines), expands the last two :tool-call items (up to 20 output lines)
   and expands any live :streaming buffer into its markdown-rendered display lines."
  (let ((tool-indices nil))
    (loop for item in items
          for idx from 0 do
            (when (and (consp item) (eq (car item) :tool-call))
              (push idx tool-indices)))
    (setf tool-indices (nreverse tool-indices))
    (let* ((num-calls (length tool-indices))
           (expanded-indices (if (> num-calls 2)
                                 (subseq tool-indices (- num-calls 2))
                                 tool-indices))
           (out nil))
      (loop for item in items
            for idx from 0 do
              (cond
                ((and (consp item) (eq (car item) :tool-call))
                 (destructuring-bind (tag name args result) item
                   (declare (ignore tag))
                   ;; Always emit header line
                   (push (list :tool-call-header name args) out)
                   ;; If this call is one of the last two, expose up to 20 lines of output
                   (when (member idx expanded-indices)
                     (when (and result (stringp result))
                       (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) result)))
                         (when (and (plusp (length trimmed)) (string/= trimmed "(no output)"))
                           (let* ((all-lines (uiop:split-string trimmed :separator '(#\Newline)))
                                  (count (length all-lines))
                                  (shown (min 20 count)))
                             (loop for l in (subseq all-lines 0 shown) do
                               (push (list :tool-call-output l) out))
                             (when (> count 20)
                               (push (list :tool-call-output (format nil "... (+~d lines)" (- count 20)))
                                     out)))))))))
                ((streaming-line-p item)
                 (let* ((text (streaming-line-text item))
                        (spans (or (streaming-line-spans item)
                                   (when (plusp (length text))
                                     (parse-markdown-to-spans text)))))
                   (dolist (span-line spans)
                     (push span-line out))))
                (t
                 (push item out))))
      (nreverse out))))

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
  (when (plusp max-w)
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
      ((and (consp line) (eq (car line) :tool-call-header))
       ;; Render a tool call header: "→ name args" on a single strictly-bounded row
       (destructuring-bind (tag name args) line
         (declare (ignore tag))
         (let* ((prefix "→ ")
                (disp-prefix (if (> (length prefix) max-w) (subseq prefix 0 max-w) prefix))
                (name-str (format nil "~a " name))
                (raw-args (let ((*print-pretty* nil))
                            (if (stringp args) args (format nil "~s" args))))
                (args-str (one-line raw-args))
                (x start-x))
           (crt:add-string win disp-prefix :y y :x x :attributes '(:bold) :fgcolor :cyan)
           (incf x (length disp-prefix))
           (when (< x (+ start-x max-w))
             (let ((avail (- (+ start-x max-w) x)))
               (crt:add-string win (if (> (length name-str) avail) (subseq name-str 0 avail) name-str)
                               :y y :x x :attributes '(:bold) :fgcolor :yellow)
               (incf x (min (length name-str) avail))))
           (when (< x (+ start-x max-w))
             (let ((avail (- (+ start-x max-w) x)))
               (crt:add-string win (if (> (length args-str) avail) (subseq args-str 0 avail) args-str)
                               :y y :x x :attributes '(:dim) :fgcolor :white))))))
      ((and (consp line) (eq (car line) :tool-call-output))
       ;; Render an expanded tool call output line: "  │ line"
       (destructuring-bind (tag text) line
         (declare (ignore tag))
         (let* ((prefix "  │ ")
                (disp-prefix (if (> (length prefix) max-w) (subseq prefix 0 max-w) prefix))
                (raw-text (if (stringp text) text (format nil "~a" text)))
                (clean-text (one-line raw-text))
                (avail (max 0 (- max-w (length disp-prefix))))
                (truncated (if (> (length clean-text) avail) (subseq clean-text 0 avail) clean-text)))
           (crt:add-string win disp-prefix :y y :x start-x :attributes '(:dim) :fgcolor :cyan)
           (when (plusp (length truncated))
             (crt:add-string win truncated :y y :x (+ start-x (length disp-prefix))
                             :attributes '(:dim) :fgcolor :white)))))
      ((tool-call-line-p line)
       ;; Fallback for unexpanded tool call: render header
       (destructuring-bind (tag name args result) line
         (declare (ignore tag result))
         (render-styled-line win (list :tool-call-header name args) y start-x max-w)))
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
                   (incf cur-x (length chunk))))))))))))

(defun render-output-window (win state active-p)
  (when win
    (bt:with-lock-held (*output-lock*)
      (crt:clear win)
      (let* ((h (or (crt:height win) 0))
             (w (or (crt:width win) 0))
             (inner-h (max 0 (- h 2)))
             (inner-w (max 0 (- w 4)))
             (color-pair (if active-p '(:cyan :black) '(:white :black)))
             (border-attr (if active-p '(:bold) '(:dim))))
        ;; Render content inside outline (with last two tool calls expanded up to 20 lines)
        (when (and (plusp inner-h) (plusp inner-w))
          (let* ((raw-lines (output-state-lines state))
                 (lines (expand-tool-calls raw-lines))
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
                    (render-styled-line win line y 2 inner-w))))
        ;; Draw colored outline after content so borders/corners are always intact
        (draw-box-outline win " Output " color-pair border-attr)
        (crt:refresh win)))))

(defun add-modal-prompt (prompt modals)
  "Adds PROMPT to the output modal. If already thinking/streaming, adds as queued line.
   Otherwise adds as normal prompt and adds [Thinking...]."
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal)))
        (when state
          (bt:with-lock-held (*output-lock*)
            (let* ((busy (some #'active-reply-line-p (output-state-lines state)))
                   (new-line (if busy
                                 (make-queued-line prompt)
                                 (list (list (format nil "> ~a" prompt) nil nil)))))
              (if busy
                  (setf (output-state-lines state)
                        (append (output-state-lines state) (list new-line)))
                  (setf (output-state-lines state)
                        (append (output-state-lines state) (list new-line (copy-tree *thinking-line*)))))
              (setf (output-state-scroll-offset state) 0))))
        (let ((win (modal-window out-modal))
              (active-p (eq out-modal (current-modal modals))))
          (when win
            (render-output-window win state active-p)))))))

(defun append-modal-stream-token (chunk modals)
  "Appends streamed CHUNK to the active :streaming line (replacing [Thinking...] on first token),
   rendering markdown incrementally using the same parser as final replies."
  (when (and chunk (stringp chunk) (plusp (length chunk)))
    (let ((out-modal (find-modal :output modals)))
      (when out-modal
        (let ((state (modal-data out-modal))
              (text-to-parse nil)
              (should-render nil))
          (when state
            (bt:with-lock-held (*output-lock*)
              (let ((updated nil)
                    (first-token nil)
                    (new-lines nil))
                (dolist (line (output-state-lines state))
                  (cond
                    ((and (not updated) (streaming-line-p line))
                     (setf updated t)
                     (let ((combined (concatenate 'string (streaming-line-text line) chunk)))
                       (setf text-to-parse combined)
                       (push (make-streaming-line combined (streaming-line-spans line))
                             new-lines)))
                    ((and (not updated) (thinking-line-p line))
                     (setf updated t
                           first-token t
                           text-to-parse chunk)
                     (push (make-streaming-line chunk nil) new-lines))
                    (t
                     (push line new-lines))))
                (unless updated
                  (setf first-token t
                        text-to-parse chunk)
                  (push (make-streaming-line chunk nil) new-lines))
                (setf (output-state-lines state) (nreverse new-lines))
                (let* ((now (get-internal-real-time))
                       (elapsed-ms (* 1000.0
                                      (/ (- now (output-state-last-stream-render state))
                                         internal-time-units-per-second))))
                  (when (or first-token
                            (find #\Newline chunk)
                            (>= elapsed-ms *stream-render-interval-ms*))
                    (setf (output-state-last-stream-render state) now
                          should-render t)))))
            ;; Parse markdown outside *output-lock* so UI input/resizing stays responsive
            (when (and should-render text-to-parse)
              (let ((parsed (parse-markdown-to-spans text-to-parse)))
                (bt:with-lock-held (*output-lock*)
                  (let ((patched nil))
                    (dolist (line (output-state-lines state))
                      (when (and (not patched) (streaming-line-p line))
                        (setf patched t
                              (third line) parsed)))))
                (let ((win (modal-window out-modal))
                      (active-p (eq out-modal (current-modal modals))))
                  (when win
                    (render-output-window win state active-p)))))))))))

(defun add-modal-tool-call (name args result modals)
  "Inserts a (:tool-call name args result) line before [Thinking...] in the output modal.
   If prose was streamed before the tool call, finalizes it into markdown spans first."
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (tool-line (make-tool-call-line name args result))
             (new-lines nil)
             (inserted nil))
        (when state
          (bt:with-lock-held (*output-lock*)
            (dolist (line (output-state-lines state))
              (cond
                ((and (thinking-line-p line) (not inserted))
                 (setf inserted t)
                 (push tool-line new-lines)
                 (push line new-lines))
                ((and (streaming-line-p line) (not inserted))
                 (setf inserted t)
                 (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                          (streaming-line-text line))))
                   (when (plusp (length text))
                     (dolist (ml (parse-markdown-to-spans text))
                       (push ml new-lines))))
                 (push tool-line new-lines)
                 (push (copy-tree *thinking-line*) new-lines))
                (t
                 (push line new-lines))))
            (unless inserted
              (push tool-line new-lines))
            (setf (output-state-lines state) (nreverse new-lines))
            (setf (output-state-scroll-offset state) 0)))
        (let ((win (modal-window out-modal))
              (active-p (eq out-modal (current-modal modals))))
          (when win
            (render-output-window win state active-p)))))))

(defun commit-modal-reply (reply modals)
  "Finalizes the active [Thinking...] or :streaming line into permanent markdown spans
   and promotes the next queued prompt if any."
  (let ((out-modal (find-modal :output modals)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (reply-str (if reply (string reply) ""))
             (reply-lines (when (plusp (length reply-str))
                            (parse-markdown-to-spans reply-str))))
        (when state
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-lines state)
                  (commit-reply-to-lines (output-state-lines state) reply-lines))
            (setf (output-state-scroll-offset state) 0)))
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
        (when state
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-lines state)
                  (append (output-state-lines state) new-lines))
            (setf (output-state-scroll-offset state) 0)))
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
        (when state
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-lines state) nil)
            (setf (output-state-scroll-offset state) 0)))
        (when win
          (render-output-window win state active-p))))))

(defun scroll-output-up (modal modals &optional (n 1))
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (active-p (eq modal (current-modal modals))))
    (when (and state win)
      (bt:with-lock-held (*output-lock*)
        (incf (output-state-scroll-offset state) n))
      (render-output-window win state active-p))))

(defun scroll-output-down (modal modals &optional (n 1))
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (active-p (eq modal (current-modal modals))))
    (when (and state win)
      (bt:with-lock-held (*output-lock*)
        (decf (output-state-scroll-offset state) n)
        (when (< (output-state-scroll-offset state) 0)
          (setf (output-state-scroll-offset state) 0)))
      (render-output-window win state active-p))))

(defun set-output-bindings (modal)
  (add-modal-binding modal :up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-up m modals 1))
                     "Scroll output up one line")
  (add-modal-binding modal :down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-down m modals 1))
                     "Scroll output down one line")
  (add-modal-binding modal #\k
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-up m modals 1))
                     "Scroll output up one line")
  (add-modal-binding modal #\j
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (scroll-output-down m modals 1))
                     "Scroll output down one line")
  (add-modal-binding modal :page-up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (- (crt:height win) 2)) 10)))
                         (scroll-output-up m modals step)))
                     "Scroll output up one page")
  (add-modal-binding modal :page-down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (- (crt:height win) 2)) 10)))
                         (scroll-output-down m modals step)))
                     "Scroll output down one page")
  (add-modal-binding modal (list (code-char 24) #\o)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal))
                     "Switch focus to next modal"))

(defun create-output-modal (h w &optional (y 0) (x 0))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :enable-scrolling nil
                             :input-blocking t))
         (state (make-output-state))
         (modal (make-modal
                 :id :output
                 :window win
                 :text-p t
                 :activatable-p t
                 :data state
                 :geometry-fn (lambda (sh sw) (nth-value 0 (compute-layout sh sw)))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (st (modal-data m))
                                    (active-p (eq m (current-modal modals))))
                                (when (and w st)
                                  (render-output-window w st active-p)))))))
    (set-output-bindings modal)
    modal))
