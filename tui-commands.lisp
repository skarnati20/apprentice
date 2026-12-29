;;;; tui-commands.lisp

(in-package :apprentice)


;;;; Command Registry


(defparameter *commands* nil)
(defparameter *command-completers* (make-hash-table :test #'equal))

(defstruct command
  name
  fn
  (args "")
  (help ""))

(declaim (ftype function create-list-modal create-help-modal create-turns-modal))

(defun find-command (name &optional (commands-ls *commands*))
  (when name
    (let ((str (string-downcase (string-trim '(#\/ #\Space) (string name)))))
      (find str commands-ls :key #'command-name :test #'string=))))

(defun command-completer (command)
  "Return the registered argument completer function for COMMAND (struct or name), or NIL."
  (let ((name (cond
                ((command-p command) (command-name command))
                (command (string-downcase (string-trim '(#\/ #\Space) (string command))))
                (t nil))))
    (when name
      (gethash name *command-completers*))))

(defun register-command (name fn &key (args "") (help "") (completer nil)
                                   (commands-ls nil commands-ls-p))
  "Register a TUI slash command with NAME, handler FN (called as (FN modals &rest args)),
   usage ARGS string, HELP description, and optional argument COMPLETER function
   of signature (arg-index prefix) -> list of candidate strings."
  (let* ((str (string-downcase (string-trim '(#\/ #\Space) (string name))))
         (target-list (if commands-ls-p commands-ls *commands*))
         (existing (find str target-list :key #'command-name :test #'string=))
         (args-str (or args ""))
         (help-str (or help ""))
         (cmd (make-command :name str
                            :fn fn
                            :args args-str
                            :help help-str)))
    (if completer
        (setf (gethash str *command-completers*) completer)
        (remhash str *command-completers*))
    (if existing
        (setf (command-fn existing) fn
              (command-args existing) args-str
              (command-help existing) help-str)
        (if commands-ls-p
            (push cmd commands-ls)
            (push cmd *commands*)))
    cmd))

(defun dispatch-command (command modals &rest args)
  "Look up COMMAND and invoke its handler with MODALS and ARGS."
  (let ((cmd (cond
               ((command-p command) command)
               (t (find-command command)))))
    (if cmd
        (handler-case
            (apply (command-fn cmd) modals args)
          (error (e)
            (format nil "Command error (/~a): ~a" (command-name cmd) e)))
        (format nil "Unknown command: ~a" command))))


;;;; Command Completion & Status Hints


(defun prefix-match-p (prefix candidate)
  "Return T if CANDIDATE starts with PREFIX (case-insensitive)."
  (let ((plen (length prefix))
        (clen (length candidate)))
    (and (<= plen clen)
         (string-equal prefix candidate :end2 plen))))

(defun matching-commands (prefix &optional (commands *commands*))
  "Return commands in COMMANDS whose name starts with PREFIX (case-insensitive)."
  (let ((p (string-downcase (string-trim '(#\/ #\Space) (or prefix "")))))
    (remove-if-not (lambda (cmd) (prefix-match-p p (command-name cmd)))
                   commands)))

(defun matching-command-args (cmd arg-index prefix)
  "Return candidate argument strings for CMD at ARG-INDEX matching PREFIX."
  (let ((fn (and (command-p cmd) (command-completer cmd))))
    (when fn
      (let ((raw (ignore-errors (funcall fn arg-index prefix)))
            (p (or prefix "")))
        (remove-if-not (lambda (c) (and (stringp c) (prefix-match-p p c)))
                       raw)))))

(defun parse-command-input-for-completion (text)
  "Parse raw input TEXT for slash-command completion.
   Returns a plist with :PHASE (:COMMAND or :ARG) or NIL if TEXT is not a slash command."
  (when (and (stringp text) (plusp (length text)))
    (let* ((first-non-ws (position-if-not (lambda (c) (or (char= c #\Space) (char= c #\Tab)))
                                          text)))
      (when (and first-non-ws (char= (char text first-non-ws) #\/))
        (let* ((leading (subseq text 0 first-non-ws))
               (after-slash (subseq text (1+ first-non-ws)))
               (sp (position #\Space after-slash)))
          (if (null sp)
              (list :phase :command
                    :leading leading
                    :prefix after-slash)
              (let* ((cmd-name (subseq after-slash 0 sp))
                     (rest-str (subseq after-slash (1+ sp)))
                     (ends-with-sp (and (plusp (length rest-str))
                                        (char= (char rest-str (1- (length rest-str))) #\Space)))
                     (tokens (remove "" (uiop:split-string rest-str :separator '(#\Space))
                                     :test #'string=)))
                (multiple-value-bind (arg-index arg-prefix head)
                    (if (or (zerop (length rest-str)) ends-with-sp)
                        (values (length tokens) "" text)
                        (let* ((last-sp (position #\Space text :from-end t))
                               (h (subseq text 0 (1+ last-sp)))
                               (cur (subseq text (1+ last-sp))))
                          (values (max 0 (1- (length tokens))) cur h)))
                  (list :phase :arg
                        :leading leading
                        :command-name cmd-name
                        :arg-index arg-index
                        :prefix arg-prefix
                        :head head)))))))))

(defun command-completion-info (text &optional completion-seed completion-index (commands *commands*))
  "Compute completion candidate metadata for TEXT (optionally honoring active Tab cycling state).
   Returns a plist or NIL if TEXT is not a potentially valid command."
  (cond
    ((and completion-seed (eq (getf completion-seed :phase) :command))
     (let ((matches (matching-commands (getf completion-seed :prefix) commands)))
       (when matches
         (let* ((count (length matches))
                (idx (mod (or completion-index 0) count)))
           (list :phase :command
                 :command (nth idx matches)
                 :matches matches
                 :index idx
                 :count count
                 :leading (getf completion-seed :leading)
                 :prefix (getf completion-seed :prefix))))))
    ((and completion-seed (eq (getf completion-seed :phase) :arg))
     (let* ((cmd (find-command (getf completion-seed :command-name) commands))
            (matches (when cmd
                       (matching-command-args cmd
                                              (getf completion-seed :arg-index)
                                              (getf completion-seed :prefix)))))
       (when (and cmd matches)
         (let* ((count (length matches))
                (idx (mod (or completion-index 0) count)))
           (list :phase :arg
                 :command cmd
                 :arg-value (nth idx matches)
                 :matches matches
                 :index idx
                 :count count
                 :head (getf completion-seed :head)
                 :arg-index (getf completion-seed :arg-index)
                 :prefix (getf completion-seed :prefix))))))
    (t
     (let ((ctx (parse-command-input-for-completion text)))
       (when ctx
         (case (getf ctx :phase)
           (:command
            (let ((matches (matching-commands (getf ctx :prefix) commands)))
              (when matches
                (list :phase :command
                      :command (first matches)
                      :matches matches
                      :index 0
                      :count (length matches)
                      :leading (getf ctx :leading)
                      :prefix (getf ctx :prefix)))))
           (:arg
            (let ((cmd (find-command (getf ctx :command-name) commands)))
              (when cmd
                (let ((matches (matching-command-args cmd
                                                      (getf ctx :arg-index)
                                                      (getf ctx :prefix))))
                  (list :phase :arg
                        :command cmd
                        :arg-value (first matches)
                        :matches matches
                        :index 0
                        :count (length matches)
                        :head (getf ctx :head)
                        :arg-index (getf ctx :arg-index)
                        :prefix (getf ctx :prefix))))))))))))

(defun format-command-hint-spans (info)
  "Format completion INFO plist into a list of (text attrs fg) spans for the Status bar."
  (when info
    (let* ((phase (getf info :phase))
           (cmd (getf info :command))
           (name (command-name cmd))
           (args (command-args cmd))
           (help (command-help cmd))
           (count (or (getf info :count) 0))
           (idx (or (getf info :index) 0))
           (prefix (or (getf info :prefix) ""))
           (spans nil))
      (case phase
        (:command
         (let ((can-complete (or (> count 1)
                                 (not (string-equal prefix name)))))
           (when can-complete
             (push (list "Tab: " '(:dim) :cyan) spans))
           (push (list (format nil "/~a" name) '(:bold) :cyan) spans)
           (when (plusp (length args))
             (push (list (format nil " ~a" args) nil :yellow) spans))
           (when (> count 1)
             (push (list (format nil " (~d/~d)" (1+ idx) count) '(:dim) :white) spans))
           (when (plusp (length help))
             (push (list (format nil " — ~a" help) '(:dim) :white) spans))))
        (:arg
         (let ((arg-val (getf info :arg-value)))
           (if arg-val
               (let ((can-complete (or (> count 1)
                                       (not (string-equal prefix arg-val)))))
                 (when can-complete
                   (push (list "Tab: " '(:dim) :cyan) spans))
                 (push (list (format nil "/~a " name) '(:bold) :cyan) spans)
                 (push (list arg-val '(:bold) :yellow) spans)
                 (when (> count 1)
                   (push (list (format nil " (~d/~d)" (1+ idx) count) '(:dim) :white) spans))
                 (when (plusp (length args))
                   (push (list (format nil "  ~a" args) '(:dim) :yellow) spans))
                 (when (plusp (length help))
                   (push (list (format nil " — ~a" help) '(:dim) :white) spans)))
               (progn
                 (push (list (format nil "/~a" name) '(:bold) :cyan) spans)
                 (when (plusp (length args))
                   (push (list (format nil " ~a" args) nil :yellow) spans))
                 (when (plusp (length help))
                   (push (list (format nil " — ~a" help) '(:dim) :white) spans)))))))
      (nreverse spans))))


;;;; Argument Parsing Helpers


(defun parse-keyword-arg (str &optional default)
  "Convert STR (e.g. \"global\" or \":global\") into a keyword, or DEFAULT if NIL/empty."
  (if (and str (plusp (length (string str))))
      (intern (string-upcase (string-left-trim ":" (string str))) :keyword)
      default))

(defun parse-int-arg (str)
  "Parse STR as an integer, signaling a readable error if invalid."
  (multiple-value-bind (val pos) (parse-integer (string str) :junk-allowed t)
    (if (and val (= pos (length (string str))))
        val
        (error "Expected integer, got ~s" str))))

(defun parse-lisp-value-arg (str)
  "Parse a slash-command argument into a Lisp value (bool, number, keyword, or string)."
  (let ((s (string str)))
    (cond
      ((string-equal s "t") t)
      ((string-equal s "true") t)
      ((string-equal s "nil") nil)
      ((string-equal s "false") nil)
      ((and (plusp (length s)) (char= (char s 0) #\:))
       (parse-keyword-arg s))
      (t
       (handler-case
           (let ((*read-eval* nil))
             (let ((val (read-from-string s)))
               (if (numberp val) val s)))
         (error () s))))))

(defun parse-bool-arg (str)
  (let ((s (string-downcase (string str))))
    (cond
      ((member s '("on" "true" "t" "1" "yes") :test #'string=) t)
      ((member s '("off" "false" "nil" "0" "no") :test #'string=) nil)
      (t (error "Expected on/off, got ~s" str)))))

(defun parse-turn-spec-arg (str)
  "Parse a single index (e.g. \"2\", \"-1\") or range (e.g. \"1-4\" or \"1..4\")."
  (let* ((s (string str))
         (dots (search ".." s))
         (dash (and (null dots) (position #\- s :start 1))))
    (cond
      (dots
       (cons (parse-int-arg (subseq s 0 dots))
             (parse-int-arg (subseq s (+ dots 2)))))
      (dash
       (cons (parse-int-arg (subseq s 0 dash))
             (parse-int-arg (subseq s (1+ dash)))))
      (t
       (parse-int-arg s)))))


;;;; Keybind Introspection & Popup


(defun format-single-key (key)
  "Format a single key (character, CRT:KEY, or keyword) into a readable label."
  (cond
    ((crt:key-p key)
     (let* ((name (crt:key-name key))
            (base (cond
                    ((eq name :escape) "Esc")
                    ((keywordp name) (string-capitalize (symbol-name name)))
                    ((characterp name) (format-single-key name))
                    (t (format nil "~a" name)))))
       (format nil "~@[C-~*~]~@[M-~*~]~@[S-~*~]~a"
               (crt:key-ctrl key)
               (crt:key-alt key)
               (crt:key-shift key)
               base)))
    ((characterp key)
     (let ((code (char-code key)))
       (cond
         ((or (char= key #\Newline) (char= key #\Return)) "Enter")
         ((or (char= key #\Backspace) (char= key #\Rubout)) "Backspace")
         ((char= key #\Tab) "Tab")
         ((char= key #\Space) "Space")
         ((= code 27) "Esc")
         ((<= 1 code 26)
          (format nil "C-~a" (code-char (+ (char-code #\a) (1- code)))))
         (t (string key)))))
    ((keywordp key)
     (cond
       ((eq key :escape) "Esc")
       (t (string-capitalize (symbol-name key)))))
    (t (format nil "~a" key))))

(defun format-key-spec (spec)
  "Format a single key or key sequence list (e.g. (list (code-char 24) #\\o) -> \"C-x o\")."
  (if (consp spec)
      (format nil "~{~a~^ ~}" (mapcar #'format-single-key spec))
      (format-single-key spec)))

(defun collect-modal-keybind-docs (modal)
  "Return deduplicated list of (key-label description) pairs for MODAL."
  (let ((seen nil)
        (out nil))
    (dolist (pair (modal-keybind-docs modal))
      (destructuring-bind (spec desc) pair
        (let* ((label (format-key-spec spec))
               (sig (cons label desc)))
          (unless (member sig seen :test #'equal)
            (push sig seen)
            (push (list label desc) out)))))
    (nreverse out)))

(defun build-keybind-entries (modals)
  "Build section + keybind entries for the Keybinds popup modal from MODALS."
  (let ((entries nil))
    (dolist (m modals)
      (let ((title (string-capitalize (symbol-name (modal-id m))))
            (docs (collect-modal-keybind-docs m)))
        (push (list :section title) entries)
        (if docs
            (dolist (d docs)
              (destructuring-bind (label desc) d
                (push (list (format nil "  ~a" label) "" desc) entries)))
            (push (list "  (none)" "" "No keybindings") entries))))
    (nreverse entries)))

(defun create-keybinds-modal (scr modals)
  "Create a centered, navigable Keybinds popup modal showing each modal's keybindings."
  (create-list-modal scr
                     :id :keybinds
                     :title " Keybinds "
                     :entries (build-keybind-entries modals)))


;;;; View & Selector Modals (Models, Subagent Models, Loops, Chats)


(defun build-model-selector-entries (active-name)
  "Build (entries active-index) for all registered models in *MODELS-LIST*."
  (let ((entries nil)
        (active-idx 0))
    (loop for m in *models-list*
          for idx from 0 do
            (let* ((name (model-name m))
                   (active-p (and active-name (equalp name active-name)))
                   (win (model-context-window m))
                   (desc (if (and (numberp win) (plusp win))
                             (format nil "Context window: ~a" (format-token-count win))
                             "")))
              (when active-p (setf active-idx idx))
              (push (list name (if active-p "[active]" "") desc name) entries)))
    (values (nreverse entries) active-idx)))

(defun create-models-modal (scr &optional modals)
  (declare (ignore modals))
  (multiple-value-bind (entries active-idx)
      (build-model-selector-entries (ignore-errors (model)))
    (create-list-modal scr
                       :id :models
                       :title " Models "
                       :entries entries
                       :initial-selected active-idx
                       :compact t
                       :on-select (lambda (name next-modals)
                                    (let ((msg (with-output-to-string (*standard-output*)
                                                 (set-model name))))
                                      (add-modal-output (if (plusp (length msg))
                                                            msg
                                                            (format nil "Set model to `~a`" name))
                                                        next-modals))))))

(defun create-subagent-models-modal (scr &optional modals)
  (declare (ignore modals))
  (multiple-value-bind (entries active-idx)
      (build-model-selector-entries (ignore-errors (subagent-model)))
    (create-list-modal scr
                       :id :subagent-models
                       :title " Subagent Models "
                       :entries entries
                       :initial-selected active-idx
                       :compact t
                       :on-select (lambda (name next-modals)
                                    (let ((msg (with-output-to-string (*standard-output*)
                                                 (set-subagent-model name))))
                                      (add-modal-output (if (plusp (length msg))
                                                            msg
                                                            (format nil "Set subagent model to `~a`" name))
                                                        next-modals))))))

(defun loop-description (loop-key loop-sym)
  (case loop-key
    (:standard     "Standard coding agent loop")
    (:little-coder "Local model loop with thinking and overflow retry")
    (:apprentice   "Delegates investigation and edits to subagents")
    (otherwise     (let ((doc (and (symbolp loop-sym) (documentation loop-sym 'function))))
                     (if doc (one-line doc) "")))))

(defun build-loop-selector-entries ()
  "Build (entries active-index) for all registered loops in *LOOPS-LIST*."
  (let ((entries nil)
        (active-idx 0)
        (cur (ignore-errors (current-loop))))
    (loop for (loop-key . loop-sym) in *loops-list*
          for idx from 0 do
            (let* ((name (string-downcase (symbol-name loop-key)))
                   (active-p (eq loop-key cur))
                   (desc (loop-description loop-key loop-sym)))
              (when active-p (setf active-idx idx))
              (push (list name (if active-p "[active]" "") desc loop-key) entries)))
    (values (nreverse entries) active-idx)))

(defun create-loops-modal (scr &optional modals)
  (declare (ignore modals))
  (multiple-value-bind (entries active-idx)
      (build-loop-selector-entries)
    (create-list-modal scr
                       :id :loops
                       :title " Loops "
                       :entries entries
                       :initial-selected active-idx
                       :compact t
                       :on-select (lambda (loop-key next-modals)
                                    (set-loop loop-key)
                                    (add-modal-output
                                     (format nil "Set loop to `~(~a~)`" loop-key)
                                     next-modals)))))

(defun fetch-tui-chat-groups ()
  "Return (values anchor-convos global-convos) using the existing conversation store API."
  (let ((anchor-convos (when *anchor-dir*
                         (list-conversations *convo-store* :from-anchor t)))
        (global-convos (list-conversations *convo-store* :from-anchor nil)))
    (values anchor-convos global-convos)))

(defun build-chat-selector-entries ()
  "Build (entries initial-index) for saved conversations grouped into Anchor and Global."
  (multiple-value-bind (anchor-convos global-convos) (fetch-tui-chat-groups)
    (let* ((cur (ensure-conversation))
           (cur-id (conversation-id cur))
           (entries nil)
           (active-idx nil)
           (first-item-idx nil))
      (flet ((add-group (label items from-anchor-p)
               (when items
                 (push (list :section label) entries)
                 (dolist (c items)
                   (let* ((idx (length entries))
                          (cid (or (conversation-slim-id c) ""))
                          (name (or (conversation-slim-name c) cid))
                          (desc (conversation-slim-description c))
                          (saved (format-timestamp (conversation-slim-last-saved c)))
                          (active-p (and cur-id (equal cid cur-id)))
                          (meta (format nil "~@[~a~]~@[ - ~a~]"
                                        saved
                                        (and desc (plusp (length desc)) desc))))
                     (unless first-item-idx (setf first-item-idx idx))
                     (when active-p (setf active-idx idx))
                     (push (list (format nil "  ~a" name)
                                 (if active-p "[active]" "")
                                 meta
                                 (cons cid from-anchor-p))
                           entries))))))
        (when *anchor-dir*
          (add-group (format nil "Anchor (~a)" *anchor-dir*) anchor-convos t))
        (add-group "Global" global-convos nil))
      (values (nreverse entries) (or active-idx first-item-idx 0)))))

(defun create-chats-modal (scr &optional modals)
  (declare (ignore modals))
  (multiple-value-bind (entries active-idx)
      (build-chat-selector-entries)
    (create-list-modal scr
                       :id :chats
                       :title " Chats "
                       :entries entries
                       :initial-selected active-idx
                       :compact t
                       :on-select (lambda (choice next-modals)
                                    (destructuring-bind (cid . from-anchor-p) choice
                                      (clear-live-token-history)
                                      (let ((msg (handler-case
                                                     (with-output-to-string (*standard-output*)
                                                       (load-chat cid :from-anchor from-anchor-p)
                                                       (sync-active-session-conversation))
                                                   (error (e)
                                                     (format nil "Error loading chat: ~a" e)))))
                                        (when (plusp (length msg))
                                          (add-modal-output (string-trim '(#\Newline #\Space) msg)
                                                            next-modals))))))))


;;;; Default TUI Commands


(defun format-commands-text (&optional (commands *commands*))
  (with-output-to-string (out)
    (dolist (cmd commands)
      (let ((a (command-args cmd)))
        (format out "/~a~@[ ~a~] - ~a~%"
                (command-name cmd)
                (and (plusp (length a)) a)
                (command-help cmd))))))

(defun scope-arg-completer (&optional (pos 0))
  (lambda (idx prefix)
    (declare (ignore prefix))
    (when (= idx pos)
      '("anchor" "global"))))

(defun saved-chat-id-candidates ()
  (ignore-errors
    (multiple-value-bind (anchor-convos global-convos) (fetch-tui-chat-groups)
      (remove-duplicates
       (remove-if-not (lambda (s) (and (stringp s) (plusp (length s))))
                      (mapcar #'conversation-slim-id
                              (append anchor-convos global-convos)))
       :test #'string=))))

(defun add-default-commands ()
  (setf *commands* nil)
  (clrhash *command-completers*)

  (let ((model-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              (mapcar #'model-name *models-list*))))
        (loop-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              (mapcar (lambda (p) (string-downcase (symbol-name (car p))))
                      *loops-list*))))
        (chat-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              (saved-chat-id-candidates))))
        (delete-chat-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (case idx
              (0 (saved-chat-id-candidates))
              (1 '("anchor" "global")))))
        (anchor-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              (ignore-errors
                (mapcar (lambda (a) (string-downcase (string a)))
                        (available-anchors))))))
        (bool-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              '("on" "off"))))
        (layout-completer
          (lambda (idx prefix)
            (declare (ignore prefix))
            (when (= idx 0)
              (mapcar (lambda (m) (string-downcase (symbol-name m)))
                      *tui-layout-modes*)))))

    ;; TUI control
    (register-command "help"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (throw 'modal-action (list :push-modal #'create-help-modal)))
                      :args ""
                      :help "Open the interactive help modal")

    (register-command "keybinds"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (throw 'modal-action (list :push-modal #'create-keybinds-modal)))
                      :args ""
                      :help "Open modal showing keybindings for each modal")

    (register-command "clear"
                      (lambda (modals &rest args)
                        (declare (ignore args))
                        (clear)
                        (sync-active-session-conversation)
                        (clear-live-token-history)
                        (when modals (clear-output-modal modals))
                        "Cleared conversation.")
                      :args ""
                      :help "Clear current conversation and output")

    (register-command "new-window"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (throw 'modal-action :new-output-window))
                      :args ""
                      :help "Create a new output window with dedicated input and conversation")

    (register-command "close-window"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (if (> (workspace-output-count) 1)
                            (throw 'modal-action :close-output-window)
                            "Cannot close the last output window."))
                      :args ""
                      :help "Close the currently targeted output window")

    (register-command "layout"
                      (lambda (modals &optional mode &rest rest)
                        (declare (ignore modals rest))
                        (if mode
                            (let ((kw (parse-keyword-arg mode)))
                              (unless (member kw *tui-layout-modes* :test #'eq)
                                (error "Unknown layout ~s. Valid: ~{~(~a~)~^, ~}"
                                       mode *tui-layout-modes*))
                              (throw 'modal-action (list :set-layout kw)))
                            (throw 'modal-action :cycle-layout)))
                      :args "[mode]"
                      :help "Cycle or set tmux-style window layout configuration"
                      :completer layout-completer)

    (register-command "quit"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (throw 'tui-exit nil))
                      :args ""
                      :help "Exit the TUI")

    (register-command "exit"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (throw 'tui-exit nil))
                      :args ""
                      :help "Exit the TUI")

    ;; Combined View & Selector commands
    (register-command "models"
                      (lambda (modals &optional name &rest rest)
                        (declare (ignore modals rest))
                        (if name
                            (set-model name)
                            (throw 'modal-action (list :push-modal #'create-models-modal))))
                      :args "[name]"
                      :help "View and select the active model"
                      :completer model-completer)

    (register-command "subagent-models"
                      (lambda (modals &optional name &rest rest)
                        (declare (ignore modals rest))
                        (if name
                            (set-subagent-model name)
                            (throw 'modal-action (list :push-modal #'create-subagent-models-modal))))
                      :args "[name]"
                      :help "View and select the subagent model"
                      :completer model-completer)

    (register-command "loops"
                      (lambda (modals &optional loop-name &rest rest)
                        (declare (ignore modals rest))
                        (if loop-name
                            (let ((kw (parse-keyword-arg loop-name)))
                              (set-loop kw)
                              (format nil "Set loop to `~(~a~)`" kw))
                            (throw 'modal-action (list :push-modal #'create-loops-modal))))
                      :args "[loop]"
                      :help "View and select the active agent loop"
                      :completer loop-completer)

    (register-command "chats"
                      (lambda (modals &optional id &rest rest)
                        (declare (ignore modals rest))
                        (cond
                          (id
                           (clear-live-token-history)
                           (load-chat id))
                          ((multiple-value-bind (a g) (fetch-tui-chat-groups)
                             (and (null a) (null g)))
                           "No saved conversations found.")
                          (t
                           (throw 'modal-action (list :push-modal #'create-chats-modal)))))
                      :args "[id]"
                      :help "Browse and load saved conversations"
                      :completer chat-completer)

    ;; Conversation actions
    (register-command "save-chat"
                      (lambda (modals &optional arg1 arg2 &rest rest)
                        (declare (ignore modals rest))
                        (let* ((convo (ensure-conversation))
                               (arg1-kw (and arg1
                                             (member (string-downcase (string-left-trim ":" arg1))
                                                     '("anchor" "global") :test #'string=)
                                             (parse-keyword-arg arg1)))
                               (name (cond
                                       (arg2 arg1)
                                       ((and arg1-kw (conversation-name convo)) nil)
                                       (t arg1)))
                               (level (cond
                                        (arg2 (parse-keyword-arg arg2))
                                        ((and arg1-kw (conversation-name convo)) arg1-kw)
                                        (t nil)))
                               (from-anchor (case level
                                              (:global nil)
                                              (:anchor
                                               (unless *anchor-dir*
                                                 (error "No anchor dir set. Use /set-anchor-dir <dir> or /save-chat <name> global"))
                                               t)
                                              ((nil) (if *anchor-dir* t nil))
                                              (otherwise
                                               (error "Unknown scope ~s. Use anchor or global." (or arg2 arg1))))))
                          (when level
                            (setf (conversation-save-path convo) nil))
                          (let ((new-id (when (and name
                                                   (not (equal name (conversation-name convo))))
                                          (string-downcase (substitute #\- #\Space name)))))
                            (save-chat name :id new-id :from-anchor from-anchor)
                            (format t "Scope: ~a~%" (if from-anchor "anchor" "global"))
                            nil)))
                      :args "[name] [anchor|global]"
                      :help "Save current conversation to anchor or global store"
                      :completer (scope-arg-completer 1))

    (register-command "delete-chat"
                      (lambda (modals &optional id level &rest rest)
                        (declare (ignore modals rest))
                        (unless id (error "Usage: /delete-chat <id> [anchor|global]"))
                        (let* ((lvl (when level (parse-keyword-arg level)))
                               (from-anchor (case lvl
                                              (:global nil)
                                              (:anchor t)
                                              ((nil) t)
                                              (otherwise
                                               (error "Unknown scope ~s. Use anchor or global." level)))))
                          (if (delete-chat id :from-anchor from-anchor)
                              (format nil "Deleted conversation `~a`." id)
                              (format nil "Conversation not found: ~a" id))))
                      :args "<id> [anchor|global]"
                      :help "Delete a saved conversation by id (anchor or global)"
                      :completer delete-chat-completer)

    (register-command "show-turns"
                      (lambda (modals &rest specs)
                        (declare (ignore modals))
                        (let* ((history (conversation-chat-history (ensure-conversation)))
                               (n (length history))
                               (indices (when specs
                                          (expand-index-specs
                                           (mapcar #'parse-turn-spec-arg specs) n))))
                          (cond
                            ((zerop n)
                             "No turns in current conversation.")
                            ((and specs (null indices))
                             "No matching turns found.")
                            (t
                             (throw 'modal-action
                               (list :push-modal
                                     (lambda (scr ms)
                                       (create-turns-modal scr ms indices))))))))
                      :args "[idx|lo-hi ...]"
                      :help "Browse conversation turns and press Enter to inspect one")

    (register-command "drop-turns"
                      (lambda (modals &rest specs)
                        (declare (ignore modals))
                        (unless specs (error "Usage: /drop-turns <idx|lo-hi ...>"))
                        (apply #'drop-turns (mapcar #'parse-turn-spec-arg specs))
                        (format nil "Dropped turns (~d remaining)." (length *chat-history*)))
                      :args "<idx|lo-hi ...>"
                      :help "Remove turns from the current conversation")

    (register-command "set-preview-limit"
                      (lambda (modals &optional val &rest rest)
                        (declare (ignore modals rest))
                        (unless val (error "Usage: /set-preview-limit <chars>"))
                        (set-preview-limit (parse-int-arg val)))
                      :args "<chars>"
                      :help "Set character preview limit for /show-turns")

    ;; Permissions & Anchors
    (register-command "allowed-dirs"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (let ((dirs (allowed-dirs)))
                          (if dirs (format nil "~{~a~^~%~}" dirs) "(none)")))
                      :args ""
                      :help "List directories tools are allowed to access")

    (register-command "add-allowed-dir"
                      (lambda (modals &optional dir &rest rest)
                        (declare (ignore modals rest))
                        (unless dir (error "Usage: /add-allowed-dir <dir>"))
                        (add-allowed-dir dir))
                      :args "<dir>"
                      :help "Allow tool access to a directory")

    (register-command "clear-allowed-dirs"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (clear-allowed-dirs)
                        "Cleared allowed directories.")
                      :args ""
                      :help "Clear all allowed directories")

    (register-command "set-anchor-dir"
                      (lambda (modals &optional dir &rest rest)
                        (declare (ignore modals rest))
                        (unless dir (error "Usage: /set-anchor-dir <dir>"))
                        (set-anchor-dir dir))
                      :args "<dir>"
                      :help "Set project anchor dir and load its preset/env/scratch")

    (register-command "anchors"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (let ((as (anchors)))
                          (if as (format nil "~{~a~^, ~}" as) "(none)")))
                      :args ""
                      :help "Show currently enabled anchors")

    (register-command "available-anchors"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (format nil "~{~a~^, ~}" (available-anchors)))
                      :args ""
                      :help "List all available anchors")

    (register-command "add-anchor"
                      (lambda (modals &optional name &rest rest)
                        (declare (ignore modals rest))
                        (unless name (error "Usage: /add-anchor <name>"))
                        (add-anchor name))
                      :args "<name>"
                      :help "Enable an anchor for the current session"
                      :completer anchor-completer)

    (register-command "clear-anchors"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (clear-anchors)
                        "Cleared anchors.")
                      :args ""
                      :help "Disable all active anchors")

    ;; Options & Tools
    (register-command "options"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (let ((opts (options)))
                          (if opts (format nil "~s" opts) "(none)")))
                      :args ""
                      :help "Show active model options")

    (register-command "add-option"
                      (lambda (modals &optional key val &rest rest)
                        (declare (ignore modals rest))
                        (unless (and key val) (error "Usage: /add-option <key> <val>"))
                        (add-option (parse-keyword-arg key) (parse-lisp-value-arg val)))
                      :args "<key> <val>"
                      :help "Set a model option (e.g. temperature 0.5)")

    (register-command "clear-options"
                      (lambda (modals &rest args)
                        (declare (ignore modals args))
                        (clear-options)
                        "Cleared options.")
                      :args ""
                      :help "Clear all active model options")

    (register-command "toggle-tool-calls"
                      (lambda (modals &optional state &rest rest)
                        (declare (ignore modals rest))
                        (if state
                            (toggle-tool-calls (parse-bool-arg state))
                            (toggle-tool-calls)))
                      :args "[on|off]"
                      :help "Toggle or set tool call trace display"
                      :completer bool-completer)

    ;; Presets, Environment & Scratch
    (register-command "save-preset"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (save-preset (parse-keyword-arg level :anchor)))
                      :args "[anchor|global]"
                      :help "Save current settings to a preset"
                      :completer (scope-arg-completer 0))

    (register-command "load-preset"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (load-preset (parse-keyword-arg level :anchor)))
                      :args "[anchor|global]"
                      :help "Load settings from a preset"
                      :completer (scope-arg-completer 0))

    (register-command "edit-preset"
                      (lambda (modals &optional key val level &rest rest)
                        (declare (ignore modals rest))
                        (unless (and key val) (error "Usage: /edit-preset <key> <val> [anchor|global]"))
                        (edit-preset (parse-keyword-arg key)
                                     (parse-lisp-value-arg val)
                                     (parse-keyword-arg level :anchor)))
                      :args "<key> <val> [level]"
                      :help "Update one key in a preset file"
                      :completer (scope-arg-completer 2))

    (register-command "list-preset"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (list-preset (parse-keyword-arg level :anchor))
                        nil)
                      :args "[anchor|global]"
                      :help "Display saved preset settings"
                      :completer (scope-arg-completer 0))

    (register-command "set-env"
                      (lambda (modals &optional key val level &rest rest)
                        (declare (ignore modals rest))
                        (unless key (error "Usage: /set-env <key> <val> [anchor|global]"))
                        (set-env key val (parse-keyword-arg level :anchor)))
                      :args "<key> <val> [level]"
                      :help "Set and persist an environment variable"
                      :completer (scope-arg-completer 2))

    (register-command "edit-env"
                      (lambda (modals &optional key val level &rest rest)
                        (declare (ignore modals rest))
                        (unless key (error "Usage: /edit-env <key> <val> [anchor|global]"))
                        (edit-env key val (parse-keyword-arg level :anchor)))
                      :args "<key> <val> [level]"
                      :help "Edit or remove a persisted environment variable"
                      :completer (scope-arg-completer 2))

    (register-command "load-env"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (load-env (parse-keyword-arg level :anchor)))
                      :args "[anchor|global]"
                      :help "Load persisted environment variables"
                      :completer (scope-arg-completer 0))

    (register-command "list-env"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (list-env (parse-keyword-arg level :anchor))
                        nil)
                      :args "[anchor|global]"
                      :help "Display persisted environment variables"
                      :completer (scope-arg-completer 0))

    (register-command "compile-scratch"
                      (lambda (modals &optional level &rest rest)
                        (declare (ignore modals rest))
                        (or (compile-scratch (parse-keyword-arg level :anchor))
                            "No scratch file found."))
                      :args "[anchor|global]"
                      :help "Compile and reload scratch.lisp extensions"
                      :completer (scope-arg-completer 0)))

  (setf *commands* (sort *commands* #'string< :key #'command-name)))

(add-default-commands)
