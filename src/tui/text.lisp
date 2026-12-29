;;;; text.lisp

(in-package :apprentice)


;;;; Newline Normalization & System Clipboard Helpers


(defun normalize-newlines (str)
  "Normalize CR and CRLF line endings in STR to LF."
  (if (find #\Return str)
      (with-output-to-string (out)
        (let ((prev-cr nil))
          (loop for ch across str do
            (cond
              ((char= ch #\Return)
               (write-char #\Newline out)
               (setf prev-cr t))
              ((char= ch #\Newline)
               (unless prev-cr
                 (write-char #\Newline out))
               (setf prev-cr nil))
              (t
               (write-char ch out)
               (setf prev-cr nil))))))
      str))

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
              (return (normalize-newlines out))))
        (error () nil)))))


;;;; Styled Span Primitives
;;;;
;;;; A span is a 3-element list (TEXT ATTRS FG), where TEXT is a string,
;;;; ATTRS is a list of Croatoan attributes (e.g. '(:bold)), and FG is a
;;;; Croatoan foreground color keyword (e.g. :cyan) or NIL.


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

(defun spans->plain-text (spans)
  "Return the concatenated plain text string for a list of (text attrs fg) SPANS."
  (with-output-to-string (out)
    (dolist (span spans)
      (when (and (consp span) (stringp (first span)))
        (write-string (first span) out)))))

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
           (let ((plain (spans->plain-text spans))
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

(defun render-styled-spans (win spans y start-x max-w &optional sel-start sel-end)
  "Render (text attrs fg) SPANS at row Y starting at START-X up to MAX-W columns.
   When SEL-START and SEL-END are provided, highlights [SEL-START, SEL-END) in reverse video."
  (when (plusp max-w)
    (let ((col 0)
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
