;;;; turns.lisp

(in-package :apprentice)


;;;; Turn Detail Viewer Modal (backed by reusable CREATE-TEXT-VIEW-MODAL)


(defun build-turn-detail-lines (idx turn)
  "Format TURN at index IDX into a list of styled span-lines for CREATE-TEXT-VIEW-MODAL."
  (let ((lines nil))
    (labels ((add-line (text &optional attrs fg)
               (dolist (part (uiop:split-string (or text "") :separator '(#\Newline)))
                 (let ((clean (string-right-trim '(#\Return) part)))
                   (push (if (plusp (length clean))
                             (list (list clean attrs fg))
                             nil)
                         lines))))
             (add-blank ()
               (push nil lines)))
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
        (add-line (make-string 50 :initial-element #\─) '(:dim) :white))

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

(defun create-turn-detail-modal (scr idx turn)
  "Create a scrollable popup modal showing the full details of TURN at index IDX."
  (create-text-view-modal scr
                          :id :turn-detail
                          :label (format nil "Turn #~d" idx)
                          :lines (build-turn-detail-lines idx turn)
                          :follow-p nil
                          :closable-p t
                          :footer-fn (lambda (state view-top end n)
                                       (declare (ignore state))
                                       (let ((range-str (if (plusp n)
                                                            (format nil "~d-~d/~d" (1+ view-top) end n)
                                                            "0/0")))
                                         (format nil "Up/Down: scroll | Space: copy | q: back   [~a]"
                                                 range-str)))))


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
