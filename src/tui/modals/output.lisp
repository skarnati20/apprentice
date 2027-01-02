;;;; output.lisp

(in-package :apprentice)


;;;; Output Transcript Line Primitives


(defparameter *thinking-line*
  '(:thinking (("[Thinking...]" (:bold) :cyan))))

(defparameter *user-prompt-attrs* '(:bold)
  "Croatoan attributes used to style user messages in the output transcript.")

(defparameter *user-prompt-color* :magenta
  "Croatoan foreground color used to style user messages in the output transcript.")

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

(defun user-prompt-line-p (line)
  (and (consp line) (eq (car line) :user-prompt)))

(defun make-user-prompt-line (prompt)
  (list :user-prompt prompt))

(defun queued-line-p (line)
  (and (consp line) (eq (car line) :queued)))

(defun make-queued-line (prompt)
  (list :queued prompt))

(defun un-queue-line (queued-line)
  "Promote a (:queued prompt) into an active (:user-prompt prompt) line."
  (make-user-prompt-line (second queued-line)))

(defun prompt-text->lines (prompt)
  "Split PROMPT into display lines with '> ' on the first line and '  ' on continuation lines."
  (let* ((raw (if (stringp prompt) prompt (format nil "~a" prompt)))
         (parts (uiop:split-string (normalize-newlines raw) :separator '(#\Newline))))
    (loop for part in parts
          for first-p = t then nil
          collect (format nil "~a~a" (if first-p "> " "  ") part))))

(defun tool-call-line-p (line)
  (and (consp line) (eq (car line) :tool-call)))

(defun make-tool-call-line (name args result)
  (list :tool-call name args result))

(defun commit-reply-to-lines (lines new-reply-lines)
  "Replace the active [Thinking...] or :streaming line with NEW-REPLY-LINES.
   If queued lines follow it, promote the first queued line to normal text
   and place [Thinking...] after it."
  (let ((result nil)
        (active-seen nil)
        (promoted nil))
    (dolist (line lines)
      (cond
        ((and (not active-seen) (active-reply-line-p line))
         (setf active-seen t)
         (dolist (rl new-reply-lines)
           (push rl result)))
        ((and active-seen (not promoted) (queued-line-p line))
         (setf promoted t)
         (push (un-queue-line line) result)
         (push (copy-tree *thinking-line*) result))
        (t
         (push line result))))
    (unless active-seen
      (dolist (rl new-reply-lines)
        (push rl result)))
    (nreverse result)))

(defun expand-tool-calls (items)
  "Expand user prompts (with surrounding blank lines), the last two :tool-call items
   (up to 20 output lines), and any live :streaming buffer in ITEMS into displayable lines."
  (let ((tool-indices nil))
    (loop for item in items
          for idx from 0 do
            (when (tool-call-line-p item)
              (push idx tool-indices)))
    (setf tool-indices (nreverse tool-indices))
    (let* ((num-calls (length tool-indices))
           (expanded-indices (if (> num-calls 2)
                                 (subseq tool-indices (- num-calls 2))
                                 tool-indices))
           (out nil)
           (after-prompt-blank nil))
      (flet ((push-line (line)
               (if (and after-prompt-blank (null line))
                   (setf after-prompt-blank nil)
                   (progn
                     (setf after-prompt-blank nil)
                     (push line out))))
             (emit-prompt (prompt line-tag &optional first-tag)
               (unless (and out (null (car out)))
                 (push nil out))
               (loop for pl in (prompt-text->lines prompt)
                     for first-p = t then nil do
                       (push (list (if (and first-p first-tag) first-tag line-tag) pl) out))
               (push nil out)
               (setf after-prompt-blank t)))
        (loop for item in items
              for idx from 0 do
                (cond
                  ((user-prompt-line-p item)
                   (emit-prompt (second item) :user-prompt-text))
                  ((queued-line-p item)
                   (emit-prompt (second item) :queued-text :queued-first-line))
                  ((tool-call-line-p item)
                   (destructuring-bind (tag name args result) item
                     (declare (ignore tag))
                     (push-line (list :tool-call-header name args))
                     (when (member idx expanded-indices)
                       (when (and result (stringp result))
                         (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) result)))
                           (when (and (plusp (length trimmed)) (string/= trimmed "(no output)"))
                             (let* ((all-lines (uiop:split-string trimmed :separator '(#\Newline)))
                                    (count (length all-lines))
                                    (shown (min 20 count)))
                               (loop for l in (subseq all-lines 0 shown) do
                                 (push-line (list :tool-call-output l)))
                               (when (> count 20)
                                 (push-line (list :tool-call-output (format nil "... (+~d lines)" (- count 20))))))))))))
                  ((streaming-line-p item)
                   (let* ((text (streaming-line-text item))
                          (spans (or (streaming-line-spans item)
                                     (when (plusp (length text))
                                       (parse-markdown-to-spans text)))))
                     (dolist (span-line spans)
                       (push-line span-line))))
                  (t
                   (push-line item)))))
      (nreverse out))))

(defun expand-output-state-lines (state)
  (expand-tool-calls (text-view-state-lines state)))

(defun display-line->spans (line)
  "Normalize any expanded output LINE into a list of (text attrs fg) spans."
  (cond
    ((null line) nil)
    ((thinking-line-p line) (second line))
    ((user-prompt-line-p line)
     (list (list (format nil "> ~a" (second line)) *user-prompt-attrs* *user-prompt-color*)))
    ((and (consp line) (eq (car line) :user-prompt-text))
     (list (list (second line) *user-prompt-attrs* *user-prompt-color*)))
    ((queued-line-p line)
     (list (list "[queued] " '(:dim) :yellow)
           (list (format nil "> ~a" (second line)) '(:dim) *user-prompt-color*)))
    ((and (consp line) (eq (car line) :queued-first-line))
     (list (list "[queued] " '(:dim) :yellow)
           (list (second line) '(:dim) *user-prompt-color*)))
    ((and (consp line) (eq (car line) :queued-text))
     (list (list "         " nil nil)
           (list (second line) '(:dim) *user-prompt-color*)))
    ((and (consp line) (eq (car line) :interrupted))
     (list (list "[Interrupted]" '(:dim) :yellow)))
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
    (t (default-line->spans line))))


;;;; Output State (extends TEXT-VIEW-STATE)


(defstruct (output-state
            (:include text-view-state
                      (follow-p t)
                      (label "Output")
                      (lines-fn #'expand-output-state-lines)
                      (line->spans-fn #'display-line->spans)))
  (last-stream-render 0))

(defmacro with-output-state ((state-var modals output-id &key (follow t) (redraw t)) &body body)
  "Resolve the target output modal's state, run BODY under *OUTPUT-LOCK*,
   invalidate the wrapped-line cache, optionally re-enable follow mode, and request redraw."
  (let ((modal-sym (gensym "OUT-MODAL")))
    `(let ((,modal-sym (resolve-output-modal ,modals ,output-id)))
       (when ,modal-sym
         (let ((,state-var (modal-data ,modal-sym)))
           (when ,state-var
             (bt:with-lock-held (*output-lock*)
               ,@body
               (text-view-invalidate ,state-var)
               ,@(when follow
                   `((unless (output-state-mark-row ,state-var)
                       (setf (output-state-follow-p ,state-var) t)))))
             ,@(when redraw
                 `((request-tui-redraw)))))))))


;;;; Output Buffer Mutations


(defun add-modal-prompt (prompt modals &key output-id (thinking t) busy)
  "Add PROMPT to the target output modal. When THINKING is true and the pane/session is
   already thinking/streaming, add as queued; otherwise add as an active user prompt
   (followed by [Thinking...] when THINKING is true)."
  (with-output-state (state modals output-id)
    (let* ((is-busy (and thinking (or busy (some #'active-reply-line-p (output-state-lines state)))))
           (new-line (if is-busy
                         (make-queued-line prompt)
                         (make-user-prompt-line prompt))))
      (setf (output-state-lines state)
            (if (or is-busy (not thinking))
                (append (output-state-lines state) (list new-line))
                (append (output-state-lines state) (list new-line (copy-tree *thinking-line*))))))))

(defun append-modal-stream-token (chunk modals &key output-id)
  "Append streamed CHUNK to the active :streaming line (replacing [Thinking...] on first token),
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
                (text-view-invalidate state)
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
                              (third line) parsed)))
                    (when patched
                      (text-view-invalidate state))))))
            (when should-render
              (request-tui-redraw))))))))

(defun add-modal-tool-call (name args result modals &key output-id)
  "Insert a (:tool-call name args result) line before [Thinking...] in the target output modal.
   If prose was streamed before the tool call, finalize it into markdown spans first."
  (let ((tool-line (make-tool-call-line name args result)))
    (with-output-state (state modals output-id)
      (let ((new-lines nil)
            (inserted nil))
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
        (setf (output-state-lines state) (nreverse new-lines))))))

(defun commit-modal-reply (reply modals &key output-id)
  "Finalize the active [Thinking...] or :streaming line into permanent markdown spans
   and promote the next queued prompt if any."
  (let* ((reply-str (if reply (string reply) ""))
         (reply-lines (when (plusp (length reply-str))
                        (parse-markdown-to-spans reply-str))))
    (with-output-state (state modals output-id)
      (setf (output-state-lines state)
            (commit-reply-to-lines (output-state-lines state) reply-lines)))))

(defun add-modal-output (text modals &key (markdown t) output-id)
  (let ((new-lines (if markdown
                       (parse-markdown-to-spans (string text))
                       (mapcar (lambda (l) (list (list l nil nil)))
                               (uiop:split-string (string text) :separator '(#\Newline))))))
    (with-output-state (state modals output-id)
      (setf (output-state-lines state)
            (append (output-state-lines state) new-lines)))))

(defun clear-output-modal (modals &key output-id)
  (with-output-state (state modals output-id :follow nil)
    (text-view-clear state :follow-p t)))

(defun clear-active-reply-lines (modal)
  "Strip any in-progress [Thinking...] or :streaming lines from output MODAL."
  (when (output-modal-p modal)
    (let ((state (modal-data modal)))
      (when (output-state-p state)
        (bt:with-lock-held (*output-lock*)
          (setf (output-state-lines state)
                (remove-if #'active-reply-line-p (output-state-lines state)))
          (text-view-invalidate state))))))

(defun output-modal-active-reply-p (modals &key output-id)
  "Return T if the target output modal currently has a [Thinking...] or :streaming line."
  (let ((out-modal (resolve-output-modal modals output-id)))
    (when out-modal
      (let ((state (modal-data out-modal)))
        (when (output-state-p state)
          (bt:with-lock-held (*output-lock*)
            (not (null (some #'active-reply-line-p (output-state-lines state))))))))))

(defun remove-last-queued-line (modals &key output-id)
  "Remove the most recently added (:queued ...) line from the target output modal.
   Returns T if a queued line was removed."
  (let ((removed nil))
    (with-output-state (state modals output-id :follow nil)
      (let* ((lines (output-state-lines state))
             (idx (position-if #'queued-line-p lines :from-end t)))
        (when idx
          (setf removed t
                (output-state-lines state)
                (append (subseq lines 0 idx) (subseq lines (1+ idx)))))))
    removed))

(defun interrupt-output-modal-reply (modals &key output-id)
  "Finalize any partially streamed text, replace [Thinking...] with [Interrupted],
   and clear any queued markers on the target output modal."
  (with-output-state (state modals output-id)
    (let ((new-lines nil)
          (interrupted-added nil))
      (dolist (line (output-state-lines state))
        (cond
          ((streaming-line-p line)
           (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return)
                                    (streaming-line-text line))))
             (when (plusp (length text))
               (dolist (ml (parse-markdown-to-spans text))
                 (push ml new-lines))))
           (push (list :interrupted) new-lines)
           (setf interrupted-added t))
          ((thinking-line-p line)
           (push (list :interrupted) new-lines)
           (setf interrupted-added t))
          ((queued-line-p line)
           nil)
          (t
           (push line new-lines))))
      (unless interrupted-added
        (push (list :interrupted) new-lines))
      (setf (output-state-lines state) (nreverse new-lines)))))


;;;; Output Modal Labels & Constructor


(defun output-modal-label (modal)
  (if (> (workspace-output-count) 1)
      (format nil "Output #~d" (output-modal-number (modal-id modal)))
      "Output"))

(defun output-modal-targeted-p (modal)
  (and (> (workspace-output-count) 1)
       (eq (modal-id modal) (workspace-active-output-id))))

(defun create-output-modal (h w &optional (y 0) (x 0) (id :output-1))
  (let* ((win (make-modal-window h w :y y :x x))
         (state (make-output-state))
         (modal (make-modal
                 :id id
                 :window win
                 :keymap (make-modal-keymap *global-keymap*)
                 :text-p t
                 :activatable-p t
                 :data state
                 :visible-fn #'output-modal-visible-p
                 :geometry-fn (lambda (sh sw) (compute-output-pane-geometry sh sw id))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (st (modal-data m))
                                    (active-p (eq m (current-modal (or modals *active-modals*)))))
                                (when (and w st)
                                  (render-text-view-window w st active-p
                                                           :label (output-modal-label m)
                                                           :targeted-p (output-modal-targeted-p m))))))))
    (set-text-view-bindings modal :closable-p nil)
    (enable-click-switch-binding modal)
    modal))
