;;;; commands.lisp

(in-package :apprentice)


;;;; Command Registry


(defparameter *commands* nil)
(defparameter *command-completers* (make-hash-table :test #'equal))

(defstruct command
  name
  fn
  (args "")
  (help ""))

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

(defun format-commands-text (&optional (commands *commands*))
  (with-output-to-string (out)
    (dolist (cmd commands)
      (let ((a (command-args cmd)))
        (format out "/~a~@[ ~a~] - ~a~%"
                (command-name cmd)
                (and (plusp (length a)) a)
                (command-help cmd))))))
