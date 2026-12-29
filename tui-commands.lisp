;;;; tui-commands.lisp

(in-package :apprentice)


;;;; Command Registry


(defparameter *commands* nil)

(defstruct command
  name
  fn
  (args "")
  (help ""))

(declaim (ftype function create-help-modal))

(defun find-command (name &optional (commands-ls *commands*))
  (when name
    (let ((str (string-downcase (string-trim '(#\/ #\Space) (string name)))))
      (find str commands-ls :key #'command-name :test #'string=))))

(defun register-command (name fn &key (args "") (help "") (commands-ls nil commands-ls-p))
  "Register a TUI slash command with NAME, handler FN, usage ARGS string, and HELP description."
  (let* ((str (string-downcase (string-trim '(#\/ #\Space) (string name))))
         (target-list (if commands-ls-p commands-ls *commands*))
         (existing (find str target-list :key #'command-name :test #'string=))
         (args-str (or args ""))
         (help-str (or help ""))
         (cmd (make-command :name str :fn fn :args args-str :help help-str)))
    (if existing
        (setf (command-fn existing) fn
              (command-args existing) args-str
              (command-help existing) help-str)
        (if commands-ls-p
            (push cmd commands-ls)
            (push cmd *commands*)))
    cmd))

(defun dispatch-command (command &rest args)
  (let ((cmd (cond
               ((command-p command) command)
               (t (find-command command)))))
    (if cmd
        (handler-case
            (apply (command-fn cmd) args)
          (error (e)
            (format nil "Command error (/~a): ~a" (command-name cmd) e)))
        (format nil "Unknown command: ~a" command))))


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


;;;; Default TUI Commands


(defun format-commands-text (&optional (commands *commands*))
  (with-output-to-string (out)
    (dolist (cmd commands)
      (let ((a (command-args cmd)))
        (format out "/~a~@[ ~a~] - ~a~%"
                (command-name cmd)
                (and (plusp (length a)) a)
                (command-help cmd))))))

(defun add-default-commands ()
  (setf *commands* nil)

  ;; TUI control
  (register-command "help"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (throw 'modal-action (list :push-modal #'create-help-modal)))
                    :args ""
                    :help "Open the interactive help modal")

  (register-command "clear"
                    (lambda (&rest args)
                      (declare (ignore args))
                      "Cleared conversation.")
                    :args ""
                    :help "Clear current conversation and output")

  (register-command "quit"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (throw 'tui-exit nil))
                    :args ""
                    :help "Exit the TUI")

  (register-command "exit"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (throw 'tui-exit nil))
                    :args ""
                    :help "Exit the TUI")

  ;; Models
  (register-command "model"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (model))
                    :args ""
                    :help "Show the currently active model")

  (register-command "set-model"
                    (lambda (&optional name &rest rest)
                      (declare (ignore rest))
                      (unless name (error "Usage: /set-model <name>"))
                      (set-model name))
                    :args "<name>"
                    :help "Switch the active model")

  (register-command "available-models"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (format nil "~{~a~^, ~}" (available-models)))
                    :args ""
                    :help "List all available models")

  (register-command "subagent-model"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (subagent-model))
                    :args ""
                    :help "Show the active subagent model")

  (register-command "set-subagent-model"
                    (lambda (&optional name &rest rest)
                      (declare (ignore rest))
                      (unless name (error "Usage: /set-subagent-model <name>"))
                      (set-subagent-model name))
                    :args "<name>"
                    :help "Switch the subagent model")

  ;; Loops
  (register-command "current-loop"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (current-loop))
                    :args ""
                    :help "Show the active agent loop")

  (register-command "set-loop"
                    (lambda (&optional loop-name &rest rest)
                      (declare (ignore rest))
                      (unless loop-name (error "Usage: /set-loop <loop>"))
                      (set-loop (parse-keyword-arg loop-name)))
                    :args "<loop>"
                    :help "Switch agent loop (standard, little-coder, apprentice)")

  (register-command "available-loops"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (format nil "~{~(~a~)~^, ~}" (available-loops)))
                    :args ""
                    :help "List all available agent loops")

  ;; Conversations
  (register-command "save-chat"
                    (lambda (&optional name &rest rest)
                      (declare (ignore rest))
                      (if name (save-chat name) (save-chat)))
                    :args "[name]"
                    :help "Save the current conversation")

  (register-command "load-chat"
                    (lambda (&optional id &rest rest)
                      (declare (ignore rest))
                      (unless id (error "Usage: /load-chat <id>"))
                      (load-chat id))
                    :args "<id>"
                    :help "Load a saved conversation by id")

  (register-command "list-chats"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (list-chats)
                      nil)
                    :args ""
                    :help "List saved conversations")

  (register-command "delete-chat"
                    (lambda (&optional id &rest rest)
                      (declare (ignore rest))
                      (unless id (error "Usage: /delete-chat <id>"))
                      (delete-chat id))
                    :args "<id>"
                    :help "Delete a saved conversation by id")

  (register-command "show-turns"
                    (lambda (&rest specs)
                      (apply #'show-turns (mapcar #'parse-turn-spec-arg specs))
                      nil)
                    :args "[idx|lo-hi ...]"
                    :help "Display turns in the current conversation")

  (register-command "drop-turns"
                    (lambda (&rest specs)
                      (unless specs (error "Usage: /drop-turns <idx|lo-hi ...>"))
                      (apply #'drop-turns (mapcar #'parse-turn-spec-arg specs))
                      (format nil "Dropped turns (~d remaining)." (length *chat-history*)))
                    :args "<idx|lo-hi ...>"
                    :help "Remove turns from the current conversation")

  (register-command "set-preview-limit"
                    (lambda (&optional val &rest rest)
                      (declare (ignore rest))
                      (unless val (error "Usage: /set-preview-limit <chars>"))
                      (set-preview-limit (parse-int-arg val)))
                    :args "<chars>"
                    :help "Set character preview limit for /show-turns")

  ;; Permissions & Anchors
  (register-command "allowed-dirs"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (let ((dirs (allowed-dirs)))
                        (if dirs (format nil "~{~a~^~%~}" dirs) "(none)")))
                    :args ""
                    :help "List directories tools are allowed to access")

  (register-command "add-allowed-dir"
                    (lambda (&optional dir &rest rest)
                      (declare (ignore rest))
                      (unless dir (error "Usage: /add-allowed-dir <dir>"))
                      (add-allowed-dir dir))
                    :args "<dir>"
                    :help "Allow tool access to a directory")

  (register-command "clear-allowed-dirs"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (clear-allowed-dirs)
                      "Cleared allowed directories.")
                    :args ""
                    :help "Clear all allowed directories")

  (register-command "set-anchor-dir"
                    (lambda (&optional dir &rest rest)
                      (declare (ignore rest))
                      (unless dir (error "Usage: /set-anchor-dir <dir>"))
                      (set-anchor-dir dir))
                    :args "<dir>"
                    :help "Set project anchor dir and load its preset/env/scratch")

  (register-command "anchors"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (let ((as (anchors)))
                        (if as (format nil "~{~a~^, ~}" as) "(none)")))
                    :args ""
                    :help "Show currently enabled anchors")

  (register-command "available-anchors"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (format nil "~{~a~^, ~}" (available-anchors)))
                    :args ""
                    :help "List all available anchors")

  (register-command "add-anchor"
                    (lambda (&optional name &rest rest)
                      (declare (ignore rest))
                      (unless name (error "Usage: /add-anchor <name>"))
                      (add-anchor name))
                    :args "<name>"
                    :help "Enable an anchor for the current session")

  (register-command "clear-anchors"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (clear-anchors)
                      "Cleared anchors.")
                    :args ""
                    :help "Disable all active anchors")

  ;; Options & Tools
  (register-command "options"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (let ((opts (options)))
                        (if opts (format nil "~s" opts) "(none)")))
                    :args ""
                    :help "Show active model options")

  (register-command "add-option"
                    (lambda (&optional key val &rest rest)
                      (declare (ignore rest))
                      (unless (and key val) (error "Usage: /add-option <key> <val>"))
                      (add-option (parse-keyword-arg key) (parse-lisp-value-arg val)))
                    :args "<key> <val>"
                    :help "Set a model option (e.g. temperature 0.5)")

  (register-command "clear-options"
                    (lambda (&rest args)
                      (declare (ignore args))
                      (clear-options)
                      "Cleared options.")
                    :args ""
                    :help "Clear all active model options")

  (register-command "toggle-tool-calls"
                    (lambda (&optional state &rest rest)
                      (declare (ignore rest))
                      (if state
                          (toggle-tool-calls (parse-bool-arg state))
                          (toggle-tool-calls)))
                    :args "[on|off]"
                    :help "Toggle or set tool call trace display")

  ;; Presets, Environment & Scratch
  (register-command "save-preset"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (save-preset (parse-keyword-arg level :anchor)))
                    :args "[anchor|global]"
                    :help "Save current settings to a preset")

  (register-command "load-preset"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (load-preset (parse-keyword-arg level :anchor)))
                    :args "[anchor|global]"
                    :help "Load settings from a preset")

  (register-command "edit-preset"
                    (lambda (&optional key val level &rest rest)
                      (declare (ignore rest))
                      (unless (and key val) (error "Usage: /edit-preset <key> <val> [anchor|global]"))
                      (edit-preset (parse-keyword-arg key)
                                   (parse-lisp-value-arg val)
                                   (parse-keyword-arg level :anchor)))
                    :args "<key> <val> [level]"
                    :help "Update one key in a preset file")

  (register-command "list-preset"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (list-preset (parse-keyword-arg level :anchor))
                      nil)
                    :args "[anchor|global]"
                    :help "Display saved preset settings")

  (register-command "set-env"
                    (lambda (&optional key val level &rest rest)
                      (declare (ignore rest))
                      (unless key (error "Usage: /set-env <key> <val> [anchor|global]"))
                      (set-env key val (parse-keyword-arg level :anchor)))
                    :args "<key> <val> [level]"
                    :help "Set and persist an environment variable")

  (register-command "edit-env"
                    (lambda (&optional key val level &rest rest)
                      (declare (ignore rest))
                      (unless key (error "Usage: /edit-env <key> <val> [anchor|global]"))
                      (edit-env key val (parse-keyword-arg level :anchor)))
                    :args "<key> <val> [level]"
                    :help "Edit or remove a persisted environment variable")

  (register-command "load-env"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (load-env (parse-keyword-arg level :anchor)))
                    :args "[anchor|global]"
                    :help "Load persisted environment variables")

  (register-command "list-env"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (list-env (parse-keyword-arg level :anchor))
                      nil)
                    :args "[anchor|global]"
                    :help "Display persisted environment variables")

  (register-command "compile-scratch"
                    (lambda (&optional level &rest rest)
                      (declare (ignore rest))
                      (or (compile-scratch (parse-keyword-arg level :anchor))
                          "No scratch file found."))
                    :args "[anchor|global]"
                    :help "Compile and reload scratch.lisp extensions")

  (setf *commands* (sort *commands* #'string< :key #'command-name)))

(add-default-commands)
