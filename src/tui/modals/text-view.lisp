;;;; text-view.lisp

(in-package :apprentice)


;;;; Reusable Scrollable Styled-Text Viewport & Selection Modal


(defun default-line->spans (line)
  "Normalize a generic raw LINE (string, span list, or NIL) into a list of (text attrs fg) spans."
  (cond
    ((null line) nil)
    ((stringp line) (list (list line nil nil)))
    ((listp line) line)
    (t (list (list (format nil "~a" line) nil nil)))))

(defstruct text-view-state
  ;; Raw source lines (or transformed dynamically by LINES-FN)
  (lines nil)
  (lines-fn nil)
  (line->spans-fn #'default-line->spans)
  (revision 0)
  ;; Cached wrapped display vector: each element is (spans . plain-text)
  (cache-vector #())
  (cache-revision -1)
  (cache-width -1)
  ;; Viewport & cursor
  (view-top 0)
  (cursor-row 0)
  (cursor-col 0)
  (follow-p nil)
  ;; WYSIWYG copy-selection state
  (mark-row nil)
  (mark-col nil)
  (drag-start-row nil)
  (drag-start-col nil)
  (copy-notice nil)
  ;; Display configuration
  (label "Text")
  (footer-fn nil))

(defun text-view-invalidate (state)
  "Mark STATE's wrapped display-line cache dirty."
  (incf (text-view-state-revision state)))

(defun text-view-clear (state &key (follow-p nil follow-p-supplied))
  "Reset STATE's content, cursor, scroll, selection, and cache."
  (setf (text-view-state-lines state) nil
        (text-view-state-view-top state) 0
        (text-view-state-cursor-row state) 0
        (text-view-state-cursor-col state) 0
        (text-view-state-mark-row state) nil
        (text-view-state-mark-col state) nil
        (text-view-state-drag-start-row state) nil
        (text-view-state-drag-start-col state) nil
        (text-view-state-copy-notice state) nil)
  (when follow-p-supplied
    (setf (text-view-state-follow-p state) follow-p))
  (text-view-invalidate state))

(defun text-view-viewport-width (win)
  "Usable content width inside WIN (excluding borders, cursor gutter, and right padding)."
  (if win
      (max 0 (- (or (crt:width win) 0) 4))
      80))

(defun text-view-viewport-height (win &optional footer-p)
  "Usable content height inside WIN (excluding borders and padding/footer row)."
  (if win
      (let ((h (or (crt:height win) 0)))
        (cond
          (footer-p (max 0 (- h 4)))
          ((>= h 4) (- h 3))
          (t (max 0 (- h 2)))))
      20))

(defun wrap-lines-to-vector (raw-lines max-w &optional (line->spans #'default-line->spans))
  "Normalize and wrap RAW-LINES to MAX-W, returning a simple-vector of (spans . plain-text) pairs."
  (let ((entries nil))
    (dolist (line raw-lines)
      (let ((spans (normalize-spans (funcall line->spans line))))
        (dolist (wline (wrap-span-line spans max-w))
          (push (cons wline (spans->plain-text wline)) entries))))
    (coerce (nreverse entries) 'simple-vector)))

(defun text-view-display-vector (state win)
  "Return the cached simple-vector of (spans . plain-text) entries for STATE at WIN's width."
  (let ((width (text-view-viewport-width win))
        (rev (text-view-state-revision state)))
    (if (and (= rev (text-view-state-cache-revision state))
             (= width (text-view-state-cache-width state)))
        (text-view-state-cache-vector state)
        (let* ((raw-lines (if (text-view-state-lines-fn state)
                              (funcall (text-view-state-lines-fn state) state)
                              (text-view-state-lines state)))
               (to-spans (or (text-view-state-line->spans-fn state) #'default-line->spans))
               (vec (wrap-lines-to-vector raw-lines width to-spans)))
          (setf (text-view-state-cache-vector state) vec
                (text-view-state-cache-revision state) rev
                (text-view-state-cache-width state) width)
          vec))))


;;;; Selection & Clipboard Extraction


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

(defun extract-selected-text (display-vec sr sc er ec)
  "Extract the selected text across DISPLAY-VEC between normalized (SR, SC) and (ER, EC)."
  (with-output-to-string (out)
    (loop for row from sr to er
          for first-p = t then nil
          for plain = (cdr (aref display-vec row))
          do (unless first-p (write-char #\Newline out))
             (multiple-value-bind (s e)
                 (line-selection-range row (length plain) sr sc er ec)
               (when (and s e (< s e))
                 (write-string (subseq plain s e) out))))))


;;;; Viewport Clamping, Title, Scrollbar & Rendering


(defun text-view-title-string (state n active-p &key label targeted-p)
  "Build the top-border title indicator for a text-view modal."
  (let* ((base (or label (text-view-state-label state) "Text"))
         (prefix (if targeted-p (format nil "~a ●" base) base)))
    (cond
      ((text-view-state-copy-notice state)
       (format nil " ~a [~a] " prefix (text-view-state-copy-notice state)))
      ((and active-p (text-view-state-mark-row state) (plusp n))
       (multiple-value-bind (sr sc er ec)
           (normalize-selection-bounds (text-view-state-mark-row state)
                                       (or (text-view-state-mark-col state) 0)
                                       (text-view-state-cursor-row state)
                                       (text-view-state-cursor-col state))
         (declare (ignore sc ec))
         (format nil " ~a [COPY Ln ~d-~d | Enter: copy, Esc: cancel] "
                 prefix (1+ sr) (1+ er))))
      ((and active-p (plusp n))
       (format nil " ~a [Ln ~d/~d, Col ~d | Space: copy] "
               prefix
               (1+ (text-view-state-cursor-row state))
               n
               (1+ (text-view-state-cursor-col state))))
      (t (format nil " ~a " prefix)))))

(defun draw-text-view-scrollbar (win track-h view-h w view-top n)
  "Draw a scrollbar thumb on the right border when content exceeds the viewport."
  (when (and (> n view-h) (plusp track-h) (plusp view-h) (>= w 2))
    (let* ((max-top (max 1 (- n view-h)))
           (thumb-h (max 1 (min track-h (round (* track-h (/ (float view-h) n))))))
           (track (max 0 (- track-h thumb-h)))
           (thumb-y (+ 1 (round (* track (/ (float view-top) max-top))))))
      (loop for y from thumb-y below (min (1+ track-h) (+ thumb-y thumb-h)) do
        (crt:add-string win "█" :y y :x (1- w) :fgcolor :cyan)))))

(defun clamp-text-view-cursor-and-view (state vec inner-h)
  "Clamp cursor-row, cursor-col, mark, and view-top against VEC and viewport height INNER-H."
  (let* ((n (length vec))
         (max-row (max 0 (1- n)))
         (max-top (max 0 (- n inner-h))))
    (cond
      ((zerop n)
       (setf (text-view-state-cursor-row state) 0
             (text-view-state-cursor-col state) 0
             (text-view-state-view-top state) 0
             (text-view-state-mark-row state) nil
             (text-view-state-mark-col state) nil))
      ((and (text-view-state-follow-p state) (null (text-view-state-mark-row state)))
       (setf (text-view-state-cursor-row state) max-row
             (text-view-state-view-top state) max-top)
       (let ((line-len (length (cdr (aref vec max-row)))))
         (setf (text-view-state-cursor-col state)
               (min (max 0 (text-view-state-cursor-col state)) line-len))))
      (t
       (let* ((row (min (max 0 (text-view-state-cursor-row state)) max-row))
              (line-len (length (cdr (aref vec row))))
              (col (min (max 0 (text-view-state-cursor-col state)) line-len))
              (top (min (max 0 (text-view-state-view-top state)) max-top)))
         (when (< row top)
           (setf top row))
         (when (>= row (+ top inner-h))
           (setf top (1+ (- row inner-h))))
         (setf top (min (max 0 top) max-top))
         (when (text-view-state-mark-row state)
           (let* ((mrow (min (max 0 (text-view-state-mark-row state)) max-row))
                  (mlen (length (cdr (aref vec mrow)))))
             (setf (text-view-state-mark-row state) mrow
                   (text-view-state-mark-col state)
                   (min (max 0 (or (text-view-state-mark-col state) 0)) mlen))))
         (setf (text-view-state-cursor-row state) row
               (text-view-state-cursor-col state) col
               (text-view-state-view-top state) top))))))

(defun render-text-view-window (win state active-p &key label targeted-p)
  "Render a scrollable styled-text viewport into WIN."
  (with-modal-frame (win h w)
    (let* ((footer-fn (text-view-state-footer-fn state))
           (track-h (max 0 (- h 2)))
           (inner-h (text-view-viewport-height win (not (null footer-fn))))
           (inner-w (text-view-viewport-width win))
           (vec (text-view-display-vector state win))
           (n (length vec))
           (start-idx 0)
           (end-idx 0))
      (multiple-value-bind (color-pair border-attr) (modal-border-style active-p targeted-p)
        (when (and (plusp inner-h) (plusp inner-w))
          (clamp-text-view-cursor-and-view state vec inner-h)
          (setf start-idx (text-view-state-view-top state)
                end-idx (min n (+ start-idx inner-h)))
          (let ((has-mark (and active-p (text-view-state-mark-row state) (plusp n))))
            (multiple-value-bind (sr sc er ec)
                (if has-mark
                    (normalize-selection-bounds (text-view-state-mark-row state)
                                                (or (text-view-state-mark-col state) 0)
                                                (text-view-state-cursor-row state)
                                                (text-view-state-cursor-col state))
                    (values nil nil nil nil))
              (loop for row from start-idx below end-idx
                    for y from 1 do
                      (let* ((entry (aref vec row))
                             (spans (car entry)))
                        (when (and active-p (= row (text-view-state-cursor-row state)))
                          (crt:add-string win ">" :y y :x 1 :attributes '(:bold) :fgcolor :cyan))
                        (if has-mark
                            (multiple-value-bind (sel-s sel-e)
                                (line-selection-range row (length (cdr entry)) sr sc er ec)
                              (render-styled-spans win spans y 2 inner-w sel-s sel-e))
                            (render-styled-spans win spans y 2 inner-w)))))))
        ;; Optional footer row inside bottom border
        (when (and footer-fn (>= h 4) (plusp inner-w))
          (let ((footer (funcall footer-fn state start-idx end-idx n)))
            (when (and footer (plusp (length footer)))
              (let ((disp (if (> (length footer) inner-w)
                              (subseq footer 0 inner-w)
                              footer)))
                (crt:add-string win disp
                                :y (- h 2) :x 2
                                :attributes '(:dim)
                                :fgcolor :white)))))
        ;; Draw outline + title + scrollbar last so borders stay crisp
        (draw-box-outline win
                          (text-view-title-string state n active-p :label label :targeted-p targeted-p)
                          color-pair
                          border-attr)
        (draw-text-view-scrollbar win track-h inner-h w (text-view-state-view-top state) n)
        ;; Leave terminal cursor on active buffer position when focused
        (cond
          ((and active-p (plusp inner-h) (plusp inner-w))
           (let* ((cur-y (if (plusp n)
                             (+ 1 (- (text-view-state-cursor-row state) (text-view-state-view-top state)))
                             1))
                  (cur-x (+ 2 (min (text-view-state-cursor-col state) (max 0 (1- inner-w))))))
             (when (<= 1 cur-y inner-h)
               (crt:move win cur-y cur-x))))
          (active-p
           (crt:move win 0 0)))))))


;;;; Navigation & Copy-Mode Operations


(defun text-view-move-vertical (modal delta)
  "Move the text-view cursor vertically by DELTA lines, scrolling as needed."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((vec (text-view-display-vector state win))
               (n (length vec))
               (max-row (max 0 (1- n)))
               (footer-p (not (null (text-view-state-footer-fn state))))
               (inner-h (max 1 (text-view-viewport-height win footer-p))))
          (setf (text-view-state-copy-notice state) nil)
          (when (plusp n)
            (when (text-view-state-follow-p state)
              (setf (text-view-state-cursor-row state) max-row
                    (text-view-state-view-top state) (max 0 (- n inner-h))))
            (let ((next-row (min max-row (max 0 (+ (text-view-state-cursor-row state) delta)))))
              (setf (text-view-state-cursor-row state) next-row
                    (text-view-state-follow-p state) (and (= next-row max-row)
                                                          (null (text-view-state-mark-row state)))))))))))

(defun text-view-scroll-viewport (modal delta)
  "Scroll the text-view viewport vertically by DELTA lines, keeping cursor inside viewport."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((vec (text-view-display-vector state win))
               (n (length vec))
               (max-row (max 0 (1- n)))
               (footer-p (not (null (text-view-state-footer-fn state))))
               (inner-h (max 1 (text-view-viewport-height win footer-p)))
               (max-top (max 0 (- n inner-h))))
          (setf (text-view-state-copy-notice state) nil)
          (when (plusp n)
            (when (text-view-state-follow-p state)
              (setf (text-view-state-view-top state) max-top
                    (text-view-state-cursor-row state) max-row))
            (let* ((cur-top (min (max 0 (text-view-state-view-top state)) max-top))
                   (next-top (min max-top (max 0 (+ cur-top delta))))
                   (cur-row (min (max 0 (text-view-state-cursor-row state)) max-row))
                   (next-row (cond
                               ((< cur-row next-top) next-top)
                               ((>= cur-row (+ next-top inner-h))
                                (min max-row (1- (+ next-top inner-h))))
                               (t cur-row))))
              (setf (text-view-state-view-top state) next-top
                    (text-view-state-cursor-row state) next-row
                    (text-view-state-follow-p state) (and (= next-top max-top)
                                                          (> delta 0)
                                                          (null (text-view-state-mark-row state)))))))))))

(defun text-view-move-horizontal (modal delta)
  "Move the text-view cursor horizontally by DELTA columns within the current line."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((vec (text-view-display-vector state win))
               (n (length vec)))
          (setf (text-view-state-copy-notice state) nil)
          (when (plusp n)
            (let* ((row (min (max 0 (text-view-state-cursor-row state)) (1- n)))
                   (line-len (length (cdr (aref vec row))))
                   (next-col (min line-len (max 0 (+ (text-view-state-cursor-col state) delta)))))
              (setf (text-view-state-cursor-row state) row
                    (text-view-state-cursor-col state) next-col))))))))

(defun text-view-toggle-mark (modal)
  "Start copy selection at the current cursor position, or cancel if already active."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((vec (text-view-display-vector state win))
               (n (length vec)))
          (setf (text-view-state-copy-notice state) nil)
          (cond
            ((zerop n) nil)
            ((text-view-state-mark-row state)
             (setf (text-view-state-mark-row state) nil
                   (text-view-state-mark-col state) nil))
            (t
             (let ((row (min (max 0 (text-view-state-cursor-row state)) (1- n))))
               (setf (text-view-state-follow-p state) nil
                     (text-view-state-cursor-row state) row
                     (text-view-state-mark-row state) row
                     (text-view-state-mark-col state) (text-view-state-cursor-col state))))))))))

(defun text-view-cancel-mark (modal)
  "Cancel any active copy selection. Returns T if a mark was active."
  (let ((state (modal-data modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let ((had-mark (not (null (text-view-state-mark-row state)))))
          (setf (text-view-state-mark-row state) nil
                (text-view-state-mark-col state) nil
                (text-view-state-drag-start-row state) nil
                (text-view-state-drag-start-col state) nil
                (text-view-state-copy-notice state) nil)
          had-mark)))))

(defun text-view-copy-selection (modal)
  "Copy the active selection (or current line if no mark is set) to the system clipboard."
  (let* ((state (modal-data modal))
         (win (modal-window modal))
         (text nil)
         (line-count 0))
    (when state
      (bt:with-lock-held (*output-lock*)
        (let* ((vec (text-view-display-vector state win))
               (n (length vec)))
          (when (plusp n)
            (let* ((r2 (min (max 0 (text-view-state-cursor-row state)) (1- n)))
                   (c2 (text-view-state-cursor-col state))
                   (r1 (if (text-view-state-mark-row state)
                           (min (max 0 (text-view-state-mark-row state)) (1- n))
                           r2))
                   (c1 (if (text-view-state-mark-row state)
                           (or (text-view-state-mark-col state) 0)
                           c2)))
              (multiple-value-bind (sr sc er ec) (normalize-selection-bounds r1 c1 r2 c2)
                (setf text (extract-selected-text vec sr sc er ec)
                      line-count (1+ (- er sr))
                      (text-view-state-mark-row state) nil
                      (text-view-state-mark-col state) nil
                      (text-view-state-drag-start-row state) nil
                      (text-view-state-drag-start-col state) nil))))))
      (when text
        (let ((ok (copy-to-system-clipboard text)))
          (bt:with-lock-held (*output-lock*)
            (setf (text-view-state-copy-notice state)
                  (if ok
                      (format nil "Copied ~d line~:p (~d chars)" line-count (length text))
                      "Clipboard copy failed"))))))))


(defun text-view-screen->buffer-pos (state win vec screen-y screen-x &key allow-scroll-p)
  "Map terminal coordinate (SCREEN-Y, SCREEN-X) to (values row col) inside STATE/WIN.
   When ALLOW-SCROLL-P is true, dragging past the top/bottom edge scrolls by 1 line."
  (let* ((n (length vec))
         (wy (crt:position-y win))
         (wx (crt:position-x win))
         (ww (or (crt:width win) 0))
         (footer-p (not (null (text-view-state-footer-fn state))))
         (inner-h (max 1 (text-view-viewport-height win footer-p)))
         (max-row (max 0 (1- n)))
         (max-top (max 0 (- n inner-h)))
         (ly (- screen-y wy))
         (lx (- screen-x wx)))
    (when (plusp n)
      (when (text-view-state-follow-p state)
        (setf (text-view-state-view-top state) max-top
              (text-view-state-cursor-row state) max-row))
      (let ((top (min (max 0 (text-view-state-view-top state)) max-top)))
        (cond
          ((and (not allow-scroll-p)
                (or (< ly 1) (> ly inner-h) (< lx 1) (>= lx (1- ww))))
           (values nil nil))
          (t
           (when allow-scroll-p
             (cond
               ((and (< ly 1) (plusp top))
                (decf top)
                (setf (text-view-state-view-top state) top))
               ((and (> ly inner-h) (< top max-top))
                (incf top)
                (setf (text-view-state-view-top state) top))))
           (let* ((clamped-ly (min inner-h (max 1 ly)))
                  (row (min max-row (max 0 (+ top (- clamped-ly 1)))))
                  (line-len (length (cdr (aref vec row))))
                  (max-col (if (plusp line-len) (1- line-len) 0))
                  (col (min max-col (max 0 (- lx 2)))))
             (values row col))))))))

(defun text-view-mouse-press (modal ev)
  "Place cursor at the clicked position inside MODAL and prime drag selection."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when (and state win (typep ev 'crt:mouse-event))
      (bt:with-lock-held (*output-lock*)
        (let ((vec (text-view-display-vector state win)))
          (multiple-value-bind (row col)
              (text-view-screen->buffer-pos state win vec
                                            (crt:position-y ev)
                                            (crt:position-x ev)
                                            :allow-scroll-p nil)
            (setf (text-view-state-copy-notice state) nil
                  (text-view-state-mark-row state) nil
                  (text-view-state-mark-col state) nil)
            (if row
                (setf (text-view-state-cursor-row state) row
                      (text-view-state-cursor-col state) col
                      (text-view-state-drag-start-row state) row
                      (text-view-state-drag-start-col state) col
                      (text-view-state-follow-p state) nil)
                (setf (text-view-state-drag-start-row state) nil
                      (text-view-state-drag-start-col state) nil))))))))

(defun text-view-mouse-drag (modal ev)
  "Update live copy-selection highlight while dragging inside MODAL."
  (let* ((state (modal-data modal))
         (win (modal-window modal)))
    (when (and state win (typep ev 'crt:mouse-event)
               (text-view-state-drag-start-row state))
      (bt:with-lock-held (*output-lock*)
        (let ((vec (text-view-display-vector state win))
              (start-row (text-view-state-drag-start-row state))
              (start-col (or (text-view-state-drag-start-col state) 0)))
          (multiple-value-bind (row col)
              (text-view-screen->buffer-pos state win vec
                                            (crt:position-y ev)
                                            (crt:position-x ev)
                                            :allow-scroll-p t)
            (when row
              (setf (text-view-state-copy-notice state) nil
                    (text-view-state-cursor-row state) row
                    (text-view-state-cursor-col state) col
                    (text-view-state-follow-p state) nil)
              (if (and (= row start-row) (= col start-col))
                  (setf (text-view-state-mark-row state) nil
                        (text-view-state-mark-col state) nil)
                  (setf (text-view-state-mark-row state) start-row
                        (text-view-state-mark-col state) start-col)))))))))

(defun text-view-mouse-release (modal ev)
  "Finish mouse drag selection, leaving any highlighted region active for Enter to copy."
  (declare (ignore ev))
  (let ((state (modal-data modal)))
    (when state
      (bt:with-lock-held (*output-lock*)
        (setf (text-view-state-drag-start-row state) nil
              (text-view-state-drag-start-col state) nil)))))

;;;; Bindings & Popup Constructor


(defun set-text-view-bindings (modal &key closable-p)
  "Install standard navigation and copy-mode keybindings on a text-view MODAL.
   When CLOSABLE-P is true, q/Q closes the modal and Esc cancels mark or closes."
  (bind-keys modal (list :up #\k)
             (lambda (m &rest args)
               (declare (ignore args))
               (text-view-move-vertical m -1))
             "Move cursor up one line")
  (bind-keys modal (list :down #\j)
             (lambda (m &rest args)
               (declare (ignore args))
               (text-view-move-vertical m 1))
             "Move cursor down one line")
  (bind-keys modal (list :left #\h)
             (lambda (m &rest args)
               (declare (ignore args))
               (text-view-move-horizontal m -1))
             "Move cursor left one char")
  (bind-keys modal (list :right #\l)
             (lambda (m &rest args)
               (declare (ignore args))
               (text-view-move-horizontal m 1))
             "Move cursor right one char")
  (add-modal-binding modal :page-up
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (st (modal-data m))
                              (footer-p (and st (not (null (text-view-state-footer-fn st)))))
                              (step (if win (max 1 (text-view-viewport-height win footer-p)) 10)))
                         (text-view-move-vertical m (- step))))
                     "Scroll up one page")
  (add-modal-binding modal :page-down
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (let* ((win (modal-window m))
                              (st (modal-data m))
                              (footer-p (and st (not (null (text-view-state-footer-fn st)))))
                              (step (if win (max 1 (text-view-viewport-height win footer-p)) 10)))
                         (text-view-move-vertical m step)))
                     "Scroll down one page")
  (add-modal-binding modal :wheel-up
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (text-view-scroll-viewport m (- *mouse-scroll-lines*)))
                     "Scroll viewport up")
  (add-modal-binding modal :wheel-down
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (text-view-scroll-viewport m *mouse-scroll-lines*))
                     "Scroll viewport down")
  (add-modal-binding modal :button-1-press
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (text-view-mouse-press m ev))
                     "Move cursor to click")
  (add-modal-binding modal :button-1-drag
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (text-view-mouse-drag m ev))
                     "Highlight text (Enter to copy)")
  (add-modal-binding modal :button-1-release
                     (lambda (m modals &optional ev &rest args)
                       (declare (ignore modals args))
                       (text-view-mouse-release m ev))
                     nil)
  (add-modal-binding modal #\Space
                     (lambda (m &rest args)
                       (declare (ignore args))
                       (text-view-toggle-mark m))
                     "Start or cancel copy selection")
  (bind-keys modal (list #\newline #\return)
             (lambda (m &rest args)
               (declare (ignore args))
               (text-view-copy-selection m))
             "Copy selection (or line) to system clipboard")
  (add-modal-binding modal :escape
                     (lambda (m modals &rest args)
                       (declare (ignore args))
                       (unless (text-view-cancel-mark m)
                         (if closable-p
                             (throw 'modal-action (pop-modal modals))
                             (handle-escape-interrupt modals :focus-input-on-recall t))))
                     (if closable-p
                         "Cancel copy selection or close modal"
                         "Cancel selection, recall queued message, or interrupt"))
  (when closable-p
    (bind-keys modal (list #\q #\Q)
               (lambda (m modals &rest args)
                 (declare (ignore m args))
                 (throw 'modal-action (pop-modal modals)))
               "Close modal")))

(defun create-text-view-modal (scr &key (id :text-view) (label "Text") lines
                                     (follow-p nil) (closable-p t)
                                     (geometry-fn #'compute-popup-layout)
                                     footer-fn)
  "Create a centered, scrollable popup modal displaying styled LINES with cursor & copy mode."
  (let* ((sh (max 1 (or (and scr (crt:height scr)) 24)))
         (sw (max 1 (or (and scr (crt:width scr)) 80))))
    (destructuring-bind (y x h w) (funcall geometry-fn sh sw)
      (let* ((win (make-modal-window h w :y y :x x))
             (state (make-text-view-state :lines lines
                                          :label label
                                          :follow-p follow-p
                                          :footer-fn footer-fn))
             (modal (make-modal
                     :id id
                     :window win
                     :text-p t
                     :activatable-p t
                     :data state
                     :geometry-fn geometry-fn
                     :render-fn (lambda (m s &optional modals)
                                  (declare (ignore s))
                                  (let ((w (modal-window m))
                                        (st (modal-data m))
                                        (active-p (eq m (current-modal (or modals *active-modals*)))))
                                    (when (and w st)
                                      (render-text-view-window w st active-p)))))))
        (set-text-view-bindings modal :closable-p closable-p)
        modal))))
