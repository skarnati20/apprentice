;;;; output.lisp

(in-package :apprentice)


;;;; System Clipboard Helpers


(defun copy-to-system-clipboard (text)
  "Copy TEXT to the system clipboard (pbcopy on macOS, wl-copy/xclip/xsel on Linux).
   Returns T on success, NIL on failure."
  (when (stringp text)
    (let ((candidates
            #+darwin '(("pbcopy"))
            #-darwin '(("wl-copy")
                       ("xclip" "-selection" "clipboard")
                       ("xsel" "--clipboard" "--input"))))
      (dolist (cmd candidates nil)
        (handler-case
            (multiple-value-bind (out err code)
                (uiop:run-program cmd
                                  :input (make-string-input-stream text)
                                  :output :string
                                  :error-output :string
                                  :ignore-error-status t)
              (declare (ignore out err))
              (when (eql code 0)
                (return t)))
          (error () nil))))))

(defun paste-from-system-clipboard ()
  "Read text from the system clipboard (pbpaste on macOS, wl-paste/xclip/xsel on Linux).
   Returns a string (with CR/CRLF normalized to LF) or NIL on failure."
  (let ((candidates
          #+darwin '(("pbpaste"))
          #-darwin '(("wl-paste" "--no-newline")
                     ("xclip" "-selection" "clipboard" "-o")
                     ("xsel" "--clipboard" "--output"))))
    (dolist (cmd candidates nil)
      (handler-case
          (multiple-value-bind (out err code)
              (uiop:run-program cmd
                                :output :string
                                :error-output :string
                                :ignore-error-status t)
            (declare (ignore err))
            (when (and (eql code 0) (stringp out))
              (let ((norm (with-output-to-string (s)
                            (let ((prev-cr nil))
                              (loop for ch across out do
                                (cond
                                  ((char= ch #\Return)
                                   (write-char #\Newline s)
                                   (setf prev-cr t))
                                  ((char= ch #\Newline)
                                   (unless prev-cr (write-char #\Newline s))
                                   (setf prev-cr nil))
                                  (t
                                   (write-char ch s)
                                   (setf prev-cr nil))))))))
                (return norm))))
        (error () nil)))))


;;;; Output Modal & Text Buffer State


(defstruct output-state
  (lines nil)
  (scroll-offset 0)
  (view-top 0)
  (cursor-row 0)
  (cursor-col 0)
  (follow-p t)
  (mark-row nil)
  (mark-col nil)
  (copy-notice nil)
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
                   (push (list :tool-call-header name args) out)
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

(defun parse-markdown (text)
  (let ((3bmd-code-blocks:*code-blocks* t))
    (3bmd-grammar:parse-doc text)))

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


;;;; Display Line Normalization, Wrapping, Selection & Rendering


(defun display-line->spans (line)
  "Normalize any expanded output LINE into a list of (text attrs fg) spans."
  (cond
    ((null line) nil)
    ((thinking-line-p line) (second line))
    ((queued-line-p line)
     (list (list (format nil "> ~a" (second line)) '(:dim) :white)))
    ((and (consp line) (eq (car line) :tool-call-header))
     (destructuring-bind (tag name args) line
       (declare (ignore tag))
       (let* ((raw-args (let ((*print-pretty* nil))
                          (if (stringp args) args (format nil "~s" args))))
              (args-str (one-line raw-args)))
         (list (list "→ " '(:bold) :cyan)
               (list (format nil "~a " name) '(:bold) :yellow)
               (list args-str '(:dim) :white)))))
    ((and (consp line) (eq (car line) :tool-call-output))
     (destructuring-bind (tag text) line
       (declare (ignore tag))
       (let* ((raw-text (if (stringp text) text (format nil "~a" text)))
              (clean-text (one-line raw-text)))
         (list (list "  │ " '(:dim) :cyan)
               (list clean-text '(:dim) :white)))))
    ((tool-call-line-p line)
     (destructuring-bind (tag name args result) line
       (declare (ignore tag result))
       (display-line->spans (list :tool-call-header name args))))
    ((stringp line)
     (list (list line nil nil)))
    ((listp line) line)
    (t (list (list (format nil "~a" line) nil nil)))))

(defun display-line->plain-text (line)
  "Return the exact plain text string corresponding to expanded display LINE."
  (with-output-to-string (out)
    (dolist (span (display-line->spans line))
      (when (and (consp span) (stringp (first span)))
        (write-string (first span) out)))))

(defun sanitize-span-text (str)
  "Normalize control characters in STR so string length matches display columns."
  (if (or (find #\Tab str) (find #\Return str))
      (with-output-to-string (out)
        (loop for ch across str do
          (cond
            ((char= ch #\Tab) (write-string "    " out))
            ((char= ch #\Return) nil)
            (t (write-char ch out)))))
      str))

(defun normalize-spans (spans)
  "Sanitize span text and drop empty spans."
  (let ((out nil))
    (dolist (span spans)
      (when (and (consp span) (first span))
        (let* ((raw (first span))
               (str (sanitize-span-text (if (stringp raw) raw (format nil "~a" raw)))))
          (when (plusp (length str))
            (push (list str (second span) (third span)) out)))))
    (nreverse out)))

(defun slice-spans (spans slice-start slice-end)
  "Return the sub-spans of SPANS covering character range [SLICE-START, SLICE-END)."
  (let ((out nil)
        (pos 0))
    (dolist (span spans)
      (destructuring-bind (str attrs fg) span
        (let* ((slen (length str))
               (span-start pos)
               (span-end (+ pos slen)))
          (when (and (< span-start slice-end) (> span-end slice-start))
            (let ((s (max 0 (- slice-start span-start)))
                  (e (min slen (- slice-end span-start))))
              (when (< s e)
                (push (list (if (and (= s 0) (= e slen))
                                str
                                (subseq str s e))
                            attrs fg)
                      out))))
          (setf pos span-end)
          (when (>= pos slice-end)
            (return)))))
    (nreverse out)))

(defun wrap-span-line (spans max-w)
  "Wrap a normalized list of (text attrs fg) SPANS into visual lines each at most MAX-W wide."
  (cond
    ((or (null spans) (<= max-w 0))
     (list spans))
    (t
     (let ((total-len 0))
       (dolist (span spans)
         (incf total-len (length (first span))))
       (if (<= total-len max-w)
           (list spans)
           (let ((plain (with-output-to-string (out)
                          (dolist (span spans)
                            (write-string (first span) out))))
                 (pos 0)
                 (wrapped nil))
             (loop while (< pos total-len) do
               (let ((end (min total-len (+ pos max-w))))
                 (if (= end total-len)
                     (progn
                       (push (slice-spans spans pos end) wrapped)
                       (setf pos end))
                     (let ((break-pos
                             (cond
                               ((char= (char plain end) #\Space) end)
                               (t
                                (let ((sp (position #\Space plain :start pos :end end :from-end t)))
                                  (when (and sp
                                             (> sp pos)
                                             (position #\Space plain :start pos :end sp :test #'char/=))
                                    sp))))))
                       (cond
                         (break-pos
                          (push (slice-spans spans pos break-pos) wrapped)
                          (setf pos (1+ break-pos)))
                         (t
                          (push (slice-spans spans pos end) wrapped)
                          (setf pos end)))))))
             (or (nreverse wrapped) (list nil))))))))

(defun wrap-display-lines (lines max-w)
  "Normalize and wrap every expanded display line in LINES to fit within MAX-W columns."
  (let ((out nil))
    (dolist (line lines)
      (let ((spans (normalize-spans (display-line->spans line))))
        (dolist (wline (wrap-span-line spans max-w))
          (push wline out))))
    (nreverse out)))

(defun output-viewport-width (win)
  "Usable content width inside WIN (excluding borders, cursor gutter, and right padding)."
  (if win
      (max 0 (- (or (crt:width win) 0) 4))
      80))

(defun output-viewport-height (win)
  "Usable content height inside WIN (excluding borders and a 1-line bottom padding row)."
  (if win
      (let ((h (or (crt:height win) 0)))
        (if (>= h 4)
            (- h 3)
            (max 0 (- h 2))))
      20))

(defun output-display-lines (state win)
  "Expand tool calls and streaming buffers in STATE and wrap lines to WIN's content width."
  (wrap-display-lines (expand-tool-calls (output-state-lines state))
                      (output-viewport-width win)))

(defun normalize-selection-bounds (r1 c1 r2 c2)
  "Order (R1, C1) and (R2, C2) into (values start-row start-col end-row end-col)."
  (if (or (< r1 r2) (and (= r1 r2) (<= c1 c2)))
      (values r1 c1 r2 c2)
      (values r2 c2 r1 c1)))

(defun line-selection-range (row line-len sr sc er ec)
  "Return (values start end) half-open character bounds selected on ROW, or (values nil nil).
   Shared by both visual highlighting and clipboard extraction so selection is exact WYSIWYG."
  (cond
    ((or (< row sr) (> row er))
     (values nil nil))
    ((and (= sr er) (= sc ec))
     (values 0 line-len))
    ((and (< sr er) (zerop sc) (zerop ec))
     (values 0 line-len))
    ((= sr er)
     (values (min sc line-len) (min (1+ ec) line-len)))
    ((= row sr)
     (values (min sc line-len) line-len))
    ((= row er)
     (values 0 (min (1+ ec) line-len)))
    (t
     (values 0 line-len))))

(defun extract-selected-text (display-lines sr sc er ec)
  "Extract the selected text across DISPLAY-LINES between normalized (SR, SC) and (ER, EC)."
  (with-output-to-string (out)
    (loop for row from sr to er
          for first-p = t then nil
          for line = (nth row display-lines)
          for plain = (display-line->plain-text line)
          do (unless first-p (write-char #\Newline out))
             (multiple-value-bind (s e)
                 (line-selection-range row (length plain) sr sc er ec)
               (when (and s e (< s e))
                 (write-string (subseq plain s e) out))))))

(defun render-styled-line (win line y start-x max-w &optional sel-start sel-end)
  "Render LINE at row Y starting at START-X up to MAX-W, highlighting [SEL-START, SEL-END) in reverse video."
  (when (plusp max-w)
    (let* ((spans (display-line->spans line))
           (col 0)
           (has-sel (and sel-start sel-end)))
      (if (and (null spans) has-sel)
          ;; Show a visible highlight cell on selected blank lines
          (crt:add-string win " " :y y :x start-x :attributes '(:reverse) :fgcolor :cyan)
          (dolist (span spans)
            (when (< col max-w)
              (destructuring-bind (str attrs fg) span
                (let* ((avail (- max-w col))
                       (chunk (if (> (length str) avail) (subseq str 0 avail) str))
                       (clen (length chunk)))
                  (when (plusp clen)
                    (if (not has-sel)
                        (crt:add-string win chunk
                                        :y y :x (+ start-x col)
                                        :attributes attrs
                                        :fgcolor fg)
                        (let* ((c-start col)
                               (c-end (+ col clen))
                               (s (max c-start sel-start))
                               (e (min c-end sel-end)))
                          (if (< s e)
                              (progn
                                ;; Before selection
                                (when (< c-start s)
                                  (crt:add-string win (subseq chunk 0 (- s c-start))
                                                  :y y :x (+ start-x c-start)
                                                  :attributes attrs
                                                  :fgcolor fg))
                                ;; Selected region
                                (crt:add-string win (subseq chunk (- s c-start) (- e c-start))
                                                :y y :x (+ start-x s)
                                                :attributes (adjoin :reverse attrs)
                                                :fgcolor (or fg :cyan))
                                ;; After selection
                                (when (< e c-end)
                                  (crt:add-string win (subseq chunk (- e c-start))
                                                  :y y :x (+ start-x e)
                                                  :attributes attrs
                                                  :fgcolor fg)))
                              (crt:add-string win chunk
                                              :y y :x (+ start-x c-start)
                                              :attributes attrs
                                              :fgcolor fg))))
                    (incf col clen))))))))))

(defun output-modal-label (modal)
  (if (> (workspace-output-count) 1)
      (format nil "Output #~d" (output-modal-number (modal-id modal)))
      "Output"))

(defun output-modal-targeted-p (modal)
  (and (> (workspace-output-count) 1)
       (eq (modal-id modal) (workspace-active-output-id))))

(defun output-title-string (state n active-p &key (label "Output") targeted-p)
  "Build the top-border title indicator for an Output modal."
  (let ((prefix (if targeted-p (format nil "~a ●" label) label)))
    (cond
      ((output-state-copy-notice state)
       (format nil " ~a [~a] " prefix (output-state-copy-notice state)))
      ((and active-p (output-state-mark-row state) (plusp n))
       (multiple-value-bind (sr sc er ec)
           (normalize-selection-bounds (output-state-mark-row state)
                                       (or (output-state-mark-col state) 0)
                                       (output-state-cursor-row state)
                                       (output-state-cursor-col state))
         (declare (ignore sc ec))
         (format nil " ~a [COPY Ln ~d-~d | Enter: copy, Esc: cancel] "
                 prefix (1+ sr) (1+ er))))
      ((and active-p (plusp n))
       (format nil " ~a [Ln ~d/~d, Col ~d | Space: copy] "
               prefix
               (1+ (output-state-cursor-row state))
               n
               (1+ (output-state-cursor-col state))))
      (t (format nil " ~a " prefix)))))

(defun draw-output-scrollbar (win track-h view-h w view-top n)
  "Draw a subtle scrollbar thumb on the right border when content exceeds the viewport."
  (when (and (> n view-h) (plusp track-h) (plusp view-h) (>= w 2))
    (let* ((max-top (max 1 (- n view-h)))
           (thumb-h (max 1 (min track-h (round (* track-h (/ (float view-h) n))))))
           (track (max 0 (- track-h thumb-h)))
           (thumb-y (+ 1 (round (* track (/ (float view-top) max-top))))))
      (loop for y from thumb-y below (min (1+ track-h) (+ thumb-y thumb-h)) do
        (crt:add-string win "█" :y y :x (1- w) :fgcolor :cyan)))))

(defun clamp-output-cursor-and-view (state lines inner-h)
  "Clamp cursor-row, cursor-col, mark, and view-top against LINES and viewport height INNER-H."
  (let* ((n (length lines))
         (max-row (max 0 (1- n)))
         (max-top (max 0 (- n inner-h))))
    (cond
      ((zerop n)
       (setf (output-state-cursor-row state) 0
             (output-state-cursor-col state) 0
             (output-state-view-top state) 0
             (output-state-scroll-offset state) 0
             (output-state-mark-row state) nil
             (output-state-mark-col state) nil))
      ((and (output-state-follow-p state) (null (output-state-mark-row state)))
       (setf (output-state-cursor-row state) max-row
             (output-state-view-top state) max-top
             (output-state-scroll-offset state) 0)
       (let ((line-len (length (display-line->plain-text (nth max-row lines)))))
         (setf (output-state-cursor-col state)
               (min (max 0 (output-state-cursor-col state)) line-len))))
      (t
       (let* ((row (min (max 0 (output-state-cursor-row state)) max-row))
              (line-len (length (display-line->plain-text (nth row lines))))
              (col (min (max 0 (output-state-cursor-col state)) line-len))
              (top (min (max 0 (output-state-view-top state)) max-top)))
         (when (< row top)
           (setf top row))
         (when (>= row (+ top inner-h))
           (setf top (1+ (- row inner-h))))
         (setf top (min (max 0 top) max-top))
         (when (output-state-mark-row state)
           (let* ((mrow (min (max 0 (output-state-mark-row state)) max-row))
                  (mlen (length (display-line->plain-text (nth mrow lines)))))
             (setf (output-state-mark-row state) mrow
                   (output-state-mark-col state)
                   (min (max 0 (or (output-state-mark-col state) 0)) mlen))))
         (setf (output-state-cursor-row state) row
               (output-state-cursor-col state) col
               (output-state-view-top state) top
               (output-state-scroll-offset state) (- max-top top)))))))

(defun render-output-window (win state active-p &key (label "Output") targeted-p)
  (when (and win (open-stream-p win))
    (bt:with-lock-held (*output-lock*)
      (crt:clear win)
      (let* ((h (or (crt:height win) 0))
             (w (or (crt:width win) 0))
             (track-h (max 0 (- h 2)))
             (inner-h (output-viewport-height win))
             (inner-w (output-viewport-width win))
             (color-pair (cond
                           (active-p '(:cyan :black))
                           (targeted-p '(:yellow :black))
                           (t '(:white :black))))
             (border-attr (if (or active-p targeted-p) '(:bold) '(:dim)))
             (lines (output-display-lines state win))
             (n (length lines)))
        (when (and (plusp inner-h) (plusp inner-w))
          (clamp-output-cursor-and-view state lines inner-h)
          (let* ((start-idx (output-state-view-top state))
                 (end-idx (min n (+ start-idx inner-h)))
                 (has-mark (and active-p (output-state-mark-row state) (plusp n))))
            (multiple-value-bind (sr sc er ec)
                (if has-mark
                    (normalize-selection-bounds (output-state-mark-row state)
                                                (or (output-state-mark-col state) 0)
                                                (output-state-cursor-row state)
                                                (output-state-cursor-col state))
                    (values nil nil nil nil))
              (loop for row from start-idx below end-idx
                    for y from 1 do
                      (let* ((line (nth row lines))
                             (plain-len (length (display-line->plain-text line))))
                        (when (and active-p (= row (output-state-cursor-row state)))
                          (crt:add-string win ">" :y y :x 1 :attributes '(:bold) :fgcolor :cyan))
                        (if has-mark
                            (multiple-value-bind (sel-s sel-e)
                                (line-selection-range row plain-len sr sc er ec)
                              (render-styled-line win line y 2 inner-w sel-s sel-e))
                            (render-styled-line win line y 2 inner-w)))))))
        ;; Draw colored outline + mode/position title + scrollbar after content
        (draw-box-outline win
                          (output-title-string state n active-p :label label :targeted-p targeted-p)
                          color-pair
                          border-attr)
        (draw-output-scrollbar win track-h inner-h w (output-state-view-top state) n)
        ;; Leave terminal cursor on active buffer position when Output is focused
        (cond
          ((and active-p (plusp inner-h) (plusp inner-w))
           (let* ((cur-y (if (plusp n)
                             (+ 1 (- (output-state-cursor-row state) (output-state-view-top state)))
                             1))
                  (cur-x (+ 2 (min (output-state-cursor-col state) (max 0 (1- inner-w))))))
             (when (<= 1 cur-y inner-h)
               (crt:move win cur-y cur-x))))
          (active-p
           (crt:move win 0 0)))
        (crt:mark-for-refresh win)))))

(defun render-output-modal-if-visible (out-modal modals)
  "Render OUT-MODAL when it has a window and is currently visible in the active layout."
  (when (and out-modal (modal-window out-modal) (modal-data out-modal)
             (output-modal-visible-p out-modal))
    (let ((modal-list (or modals *active-modals*)))
      (render-output-window (modal-window out-modal)
                            (modal-data out-modal)
                            (eq out-modal (current-modal modal-list))
                            :label (output-modal-label out-modal)
                            :targeted-p (output-modal-targeted-p out-modal)))))


;;;; Output Buffer Mutations


(defun add-modal-prompt (prompt modals &key output-id)
  "Adds PROMPT to the target output modal. If already thinking/streaming, adds as queued line.
   Otherwise adds as normal prompt and adds [Thinking...]."
  (let ((out-modal (resolve-output-modal modals output-id)))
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
              (unless (output-state-mark-row state)
                (setf (output-state-follow-p state) t
                      (output-state-scroll-offset state) 0)))))
        (request-tui-redraw)))))

(defun append-modal-stream-token (chunk modals &key output-id)
  "Appends streamed CHUNK to the active :streaming line (replacing [Thinking...] on first token),
   rendering markdown incrementally using the same parser as final replies."
  (when (and chunk (stringp chunk) (plusp (length chunk)))
    (let ((out-modal (resolve-output-modal modals output-id)))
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
            (when (and should-render text-to-parse)
              (let ((parsed (parse-markdown-to-spans text-to-parse)))
                (bt:with-lock-held (*output-lock*)
                  (let ((patched nil))
                    (dolist (line (output-state-lines state))
                      (when (and (not patched) (streaming-line-p line))
                        (setf patched t
                              (third line) parsed)))))))
            (when should-render
              (request-tui-redraw))))))))

(defun add-modal-tool-call (name args result modals &key output-id)
  "Inserts a (:tool-call name args result) line before [Thinking...] in the target output modal.
   If prose was streamed before the tool call, finalizes it into markdown spans first."
  (let ((out-modal (resolve-output-modal modals output-id)))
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
            (unless (output-state-mark-row state)
              (setf (output-state-follow-p state) t
                    (output-state-scroll-offset state) 0))))
        (request-tui-redraw)))))

(defun commit-modal-reply (reply modals &key output-id)
  "Finalizes the active [Thinking...] or :streaming line into permanent markdown spans
   and promotes the next queued prompt if any."
  (let ((out-modal (resolve-output-modal modals output-id)))
    (when out-modal
      (let* ((state (modal-data out-modal))
             (reply-str (if reply (string reply) ""))
             (reply-lines (when (plusp (length reply-str))
                            (parse-markdown-to-spans reply-str))))
        (when state
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-lines state)
                  (commit-reply-to-lines (output-state-lines state) reply-lines))
            (unless (output-state-mark-row state)
              (setf (output-state-follow-p state) t
                    (output-state-scroll-offset state) 0))))
        (request-tui-redraw)))))

(defun add-modal-output (text modals &key (markdown t) output-id)
  (let ((out-modal (resolve-output-modal modals output-id)))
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
            (unless (output-state-mark-row state)
              (setf (output-state-follow-p state) t
                    (output-state-scroll-offset state) 0))))
        (request-tui-redraw)))))

(defun clear-output-modal (modals &key output-id)
  (let ((out-modal (resolve-output-modal modals output-id)))
    (when out-modal
      (let ((state (modal-data out-modal)))
        (when state
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-lines state) nil
                  (output-state-scroll-offset state) 0
                  (output-state-view-top state) 0
                  (output-state-cursor-row state) 0
                  (output-state-cursor-col state) 0
                  (output-state-follow-p state) t
                  (output-state-mark-row state) nil
                  (output-state-mark-col state) nil
                  (output-state-copy-notice state) nil)))
        (request-tui-redraw)))))


;;;; Output Buffer Navigation & Copy Mode


(defun output-move-vertical (modal modals delta)
  "Move the buffer cursor vertically by DELTA lines, scrolling the viewport as needed."
  (declare (ignore modals))
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((lines (output-display-lines state win))
               (n (length lines))
               (max-row (max 0 (1- n)))
               (inner-h (max 1 (output-viewport-height win))))
          (setf (output-state-copy-notice state) nil)
          (when (plusp n)
            (when (output-state-follow-p state)
              (setf (output-state-cursor-row state) max-row
                    (output-state-view-top state) (max 0 (- n inner-h))))
            (let ((next-row (min max-row (max 0 (+ (output-state-cursor-row state) delta)))))
              (setf (output-state-cursor-row state) next-row
                    (output-state-follow-p state) (and (= next-row max-row)
                                                       (null (output-state-mark-row state)))))))))))

(defun output-move-horizontal (modal modals delta)
  "Move the buffer cursor horizontally by DELTA columns within the current line."
  (declare (ignore modals))
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((lines (output-display-lines state win))
               (n (length lines)))
          (setf (output-state-copy-notice state) nil)
          (when (plusp n)
            (let* ((row (min (max 0 (output-state-cursor-row state)) (1- n)))
                   (line-len (length (display-line->plain-text (nth row lines))))
                   (next-col (min line-len (max 0 (+ (output-state-cursor-col state) delta)))))
              (setf (output-state-cursor-row state) row
                    (output-state-cursor-col state) next-col))))))))

(defun output-toggle-mark (modal modals)
  "Start copy selection at the current cursor position, or cancel if already active (Space)."
  (declare (ignore modals))
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((lines (output-display-lines state win))
               (n (length lines)))
          (setf (output-state-copy-notice state) nil)
          (cond
            ((zerop n) nil)
            ((output-state-mark-row state)
             (setf (output-state-mark-row state) nil
                   (output-state-mark-col state) nil))
            (t
             (let ((row (min (max 0 (output-state-cursor-row state)) (1- n))))
               (setf (output-state-follow-p state) nil
                     (output-state-cursor-row state) row
                     (output-state-mark-row state) row
                     (output-state-mark-col state) (output-state-cursor-col state))))))))))

(defun output-cancel-mark (modal modals)
  "Cancel any active copy selection."
  (declare (ignore modals))
  (let ((state (modal-data modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (setf (output-state-mark-row state) nil
              (output-state-mark-col state) nil
              (output-state-copy-notice state) nil)))))

(defun output-copy-selection (modal modals)
  "Copy the active selection (or current line if no mark is set) to the system clipboard."
  (declare (ignore modals))
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (text nil)
         (line-count 0))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((lines (output-display-lines state win))
               (n (length lines)))
          (when (plusp n)
            (let* ((r2 (min (max 0 (output-state-cursor-row state)) (1- n)))
                   (c2 (output-state-cursor-col state))
                   (r1 (if (output-state-mark-row state)
                           (min (max 0 (output-state-mark-row state)) (1- n))
                           r2))
                   (c1 (if (output-state-mark-row state)
                           (or (output-state-mark-col state) 0)
                           c2)))
              (multiple-value-bind (sr sc er ec) (normalize-selection-bounds r1 c1 r2 c2)
                (setf text (extract-selected-text lines sr sc er ec)
                      line-count (1+ (- er sr))
                      (output-state-mark-row state) nil
                      (output-state-mark-col state) nil))))))
      (when text
        (let ((ok (copy-to-system-clipboard text)))
          (bt:with-lock-held (*output-lock*)
            (setf (output-state-copy-notice state)
                  (if ok
                      (format nil "Copied ~d line~:p (~d chars)" line-count (length text))
                      "Clipboard copy failed"))))))))

(defun scroll-output-up (modal modals &optional (n 1))
  (output-move-vertical modal modals (- n)))

(defun scroll-output-down (modal modals &optional (n 1))
  (output-move-vertical modal modals n))

(defun set-output-bindings (modal)
  (add-modal-binding modal :up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-vertical m modals -1))
                     "Move cursor up one line")
  (add-modal-binding modal :down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-vertical m modals 1))
                     "Move cursor down one line")
  (add-modal-binding modal :left
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-horizontal m modals -1))
                     "Move cursor left one char")
  (add-modal-binding modal :right
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-horizontal m modals 1))
                     "Move cursor right one char")
  (add-modal-binding modal #\k
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-vertical m modals -1))
                     "Move cursor up one line")
  (add-modal-binding modal #\j
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-vertical m modals 1))
                     "Move cursor down one line")
  (add-modal-binding modal #\h
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-horizontal m modals -1))
                     "Move cursor left one char")
  (add-modal-binding modal #\l
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-move-horizontal m modals 1))
                     "Move cursor right one char")
  (add-modal-binding modal :page-up
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (output-viewport-height win)) 10)))
                         (output-move-vertical m modals (- step))))
                     "Scroll output up one page")
  (add-modal-binding modal :page-down
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (step (if win (max 1 (output-viewport-height win)) 10)))
                         (output-move-vertical m modals step)))
                     "Scroll output down one page")
  (add-modal-binding modal #\Space
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-toggle-mark m modals))
                     "Start or cancel copy selection")
  (add-modal-binding modal #\newline
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-copy-selection m modals))
                     "Copy selection (or line) to system clipboard")
  (add-modal-binding modal #\return
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-copy-selection m modals))
                     "Copy selection (or line) to system clipboard")
  (add-modal-binding modal :escape
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (output-cancel-mark m modals))
                     "Cancel copy selection")
  (add-modal-binding modal (code-char 14)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :new-output-window))
                     "Create new output window")
  (add-modal-binding modal (code-char 23)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :cycle-layout))
                     "Cycle window layout configuration")
  (add-modal-binding modal (list (code-char 24) #\o)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal))
                     "Switch focus to next modal"))

(defun create-output-modal (h w &optional (y 0) (x 0) (id :output-1))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :enable-scrolling nil
                             :input-blocking *tui-poll-interval-ms*))
         (state (make-output-state))
         (modal (make-modal
                 :id id
                 :window win
                 :text-p t
                 :activatable-p t
                 :data state
                 :visible-fn #'output-modal-visible-p
                 :geometry-fn (lambda (sh sw) (compute-output-pane-geometry sh sw id))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (render-output-modal-if-visible m modals)))))
    (set-output-bindings modal)
    modal))
