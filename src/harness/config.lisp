;;;; config.lisp

(in-package :apprentice)


;;;; Tool Bundles


(defparameter *standard-tools*
  (list *grep-tool* *read-tool* *write-tool* *bash-tool* *eval-lisp-tool* *web-search-tool*
	*subagent-tool*))

(defparameter *little-coder-tools*
  (list *grep-tool* *read-tool* *eval-lisp-tool* *little-coder-write-tool* *little-coder-edit-tool*
	*little-coder-bash-tool* *web-search-tool*))

(defparameter *subagent-tools*
  (list *grep-tool* *read-tool* *write-tool* *eval-lisp-tool* *apprentice-replace-tool*
	*bash-tool* *web-search-tool*))

(defparameter *apprentice-tools*
  (list *grep-tool* *eval-lisp-tool* *web-search-tool* *dense-vector-search-tool* *file-tree-tool*
	*subagent-brief-tool*))


;;;; Harness State & Registries


(defparameter *models-list*
  (list *llama-cpp-model*
	*claude-sonnet-5-5-model*
	*gpt-6.2-astra-model*
	*gemini-3.8-flash-model*
	*openrouter-model*))
(defvar *model* *gemini-3.8-flash-model*
  "Default model for the agent loops.")
(defvar *subagent-model* *llama-cpp-model*
  "Model the SUBAGENT tool delegates to.")

(defparameter *anchors-list*
  (list *dense-vector-search-anchor* *file-tree-anchor*))

(defparameter *loops-list*
  '((:standard     . standard-loop)
    (:little-coder . little-coder-loop)
    (:apprentice   . apprentice-loop)))
(defvar *loop* :standard)

(defparameter *convo-stores-list*
  (list *jsonl-convo-store*))
(defvar *convo-store* *jsonl-convo-store*)

(defvar *options* nil)


;;;; Model Functions


(defun available-models ()
  "Returns available models."
  (let ((model-names (loop for model in *models-list*
			   collect (model-name model))))
    model-names))

(defun model ()
  "Returns current model."
  (model-name *model*))

(defun set-model (name)
  "Sets current model to the one corresponding to NAME."
  (let ((model (find-if (lambda (m) (equalp name (model-name m)))
			*models-list*)))
    (if model
	(progn
	  (format t "Set model to `~a`" name)
	  (setf *model* model))
	(format t "No model named ~a" name))))

(defun subagent-model ()
  "Returns current subagent model."
  (model-name *subagent-model*))

(defun set-subagent-model (name)
  "Sets subagent model to the one corresponding to NAME."
  (let ((model (find-if (lambda (m) (equalp name (model-name m)))
			*models-list*)))
    (if model
	(progn
	  (format t "Set subagent model to `~a`" name)
	  (setf *subagent-model* model))
	(format t "No model named ~a" name))))


;;;; Directory Permissions Functions


(defun allowed-dirs ()
  "Returns allowed directories already set."
  *allowed-dirs*)

(defun add-allowed-dir (dir)
  "Adds an allowed directory to current list."
  (let ((path (expand-dir dir)))
    (unless (member path *allowed-dirs* :test #'equal)
      (push path *allowed-dirs*))
    *allowed-dirs*))

(defun clear-allowed-dirs ()
  "Clears all allowed directories."
  (setf *allowed-dirs* nil))


;;;; Anchor Functions


(defun available-anchors ()
  "Returns available anchors."
  (mapcar #'anchor-name *anchors-list*))

(defun anchors ()
  "Returns currently enabled anchors."
  (mapcar #'anchor-name *anchors*))

(defun add-anchor (name)
  "Adds an anchor to the current list."
  (let ((anchor (find-if (lambda (a) (equalp name (anchor-name a)))
			 *anchors-list*)))
    (if anchor
	(progn
	  (format t "Added anchor `~a`" name)
	  (unless (member anchor *anchors* :test #'equal)
	    (push anchor *anchors*)))
	(format t "No anchor named ~a" name))))

(defun clear-anchors ()
  "Clears all anchors."
  (setf *anchors* nil))


;;;; Loop Functions


(defun available-loops ()
  "Returns all available coding loops."
  (mapcar #'car *loops-list*))

(defun current-loop ()
  "Returns current coding loop."
  *loop*)

(defun set-loop (loop-value)
  "Sets current coding loop to one corresponding to LOOP-VALUE."
  (setf *loop* loop-value))


;;;; Option Functions


(defun options ()
  "Currently enabled options passed to coding loop."
  *options*)

(defun add-option (key val)
  "Adds an option through KEY and VAL."
  (setf *options* (remove key *options* :key #'car))
  (push (cons key val) *options*))

(defun clear-options ()
  "Clears all currently set options."
  (setf *options* nil))

(defun unwrap-options (options)
  "Unwraps options to be applied to the coding loop."
  (if (and options (consp (first options)))
      (loop for (key . val) in options
	    append (list key val))
      options))


;;;; Display Settings


(defvar *preview-limit* 100
  "Characters of a turn's content SHOW-TURNS prints before cutting it.")

(defun set-preview-limit (val)
  (setf *preview-limit* val))

(defvar *show-tool-calls* t
  "When non-NIL, print tool call traces as tools run.")

(defun toggle-tool-calls (&optional (state nil state-supplied-p))
  "Toggle displaying tool calls, or explicitly set it when STATE is provided."
  (setf *show-tool-calls*
        (if state-supplied-p (not (null state)) (not *show-tool-calls*)))
  (format t "~&Tool call display: ~:[OFF~;ON~]~%" *show-tool-calls*)
  *show-tool-calls*)


;;;; Convo Store


(defun available-convo-stores ()
  "Returns all available convo stores."
  (mapcar #'convo-store-name *convo-stores-list*))

(defun set-convo-store (name)
  "Sets convo store to the one corresponding to NAME."
  (let ((convo-store (find-if (lambda (cs) (equalp name (convo-store-name cs)))
			      *convo-stores-list*)))
    (if convo-store
	(progn
	  (format t "Set convo store to `~a`" name)
	  (setf *convo-store* convo-store))
	(format t "No convo store named ~a" name))))


;;;; Presets


(defparameter *apprentice-dir* ".apprentice/")
(defparameter *preset-filename* "preset.sexp")

(defun apply-preset-data (data)
  "Applies DATA plist to the apprentice harness state."
  (loop for (key val) on data by #'cddr do
    (case key
      (:model
       (set-model val))

      (:loop
       (set-loop val))

      (:allowed-dirs
       (clear-allowed-dirs)
       (dolist (d val)
         (add-allowed-dir d)))

      (:anchors
       (clear-anchors)
       (dolist (a val)
         (add-anchor a)))

      (:options
       (setf *options* val))

      (:subagent-model
       (set-subagent-model val))

      (:subagent-loop
       (setf *subagent-loop* val))

      (:preview-limit
       (set-preview-limit val))))
  (format t "~&Loaded preset (Model: ~a | Loop: ~s)~%" (model) (current-loop))
  data)

(defun resolve-preset-dir-path (level)
  "Find the preset directory path for the given LEVEL (:anchor or :global)."
  (case level
    (:global (uiop:subpathname
	      (user-homedir-pathname)
	      *apprentice-dir*))
    (:anchor (if *anchor-dir*
		 (uiop:subpathname
		  (uiop:ensure-directory-pathname *anchor-dir*)
		  *apprentice-dir*)
		 nil))))

(defun resolve-preset-path (level)
  "Find the preset file path for the given LEVEL (:anchor or :global)."
  (let ((preset-dir-path (resolve-preset-dir-path level)))
    (when preset-dir-path
      (uiop:subpathname (uiop:ensure-directory-pathname preset-dir-path)
			*preset-filename*))))

(defun current-preset-data ()
  "Captures current harness state as a preset plist."
  (list :model          (model)
        :loop           (current-loop)
        :subagent-model (model-name *subagent-model*)
        :subagent-loop  *subagent-loop*
        :allowed-dirs   (mapcar #'namestring *allowed-dirs*)
        :anchors        (anchors)
        :options        *options*
        :preview-limit  *preview-limit*))

(defun edit-preset (key val &optional (level :anchor))
  "Updates KEY to VAL in the preset file at LEVEL (:anchor or :global)."
  (if (and (eq level :anchor) (null *anchor-dir*))
      (progn
        (format t "~&No anchor dir set.~%")
        nil)
      (let* ((dest (resolve-preset-path level))
             (data (when (and dest (uiop:file-exists-p dest))
                     (with-open-file (in dest :direction :input)
                       (read in nil nil))))
             (updated (copy-list data)))
        (setf (getf updated key) val)
        (when dest
          (ensure-directories-exist dest)
          (with-open-file (out dest :direction :output
                                    :if-exists :supersede
                                    :if-does-not-exist :create)
            (prin1 updated out)))
        updated)))

(defun save-preset (&optional (level :anchor))
  "Saves current harness configuration to LEVEL (:anchor or :global)."
  (if (and (eq level :anchor) (null *anchor-dir*))
      (format t "~&No anchor dir set.~%")
      (let ((data (current-preset-data)))
        (loop for (key val) on data by #'cddr do
          (edit-preset key val level))
        (format t "~&Saved ~a preset to ~a~%" level (resolve-preset-path level))
        data)))

(defun load-preset (&optional (level :anchor) &key silent)
  "Loads harness presets from file at LEVEL (:anchor or :global)."
  (case level
    (:anchor
     (if (null *anchor-dir*)
         (unless silent (format t "~&No anchor dir set.~%"))
         (let ((anchor-path (resolve-preset-path :anchor)))
           (if (and anchor-path (uiop:file-exists-p anchor-path))
               (progn
                 (unless silent (format t "~&Reading preset from ~a...~%" anchor-path))
                 (with-open-file (in anchor-path :direction :input)
                   (apply-preset-data (read in nil nil))))
               (unless silent (format t "~&No preset found for :anchor.~%"))))))
    (:global
     (let ((global-path (resolve-preset-path :global)))
       (if (and global-path (uiop:file-exists-p global-path))
           (progn
             (unless silent (format t "~&Reading preset from ~a...~%" global-path))
             (with-open-file (in global-path :direction :input)
               (apply-preset-data (read in nil nil))))
           (unless silent (format t "~&No preset found for :global.~%")))))
    (t
     (unless silent (format t "~&Unknown level ~s. Use :anchor or :global.~%" level))))
  nil)

(defun list-preset (&optional (level :anchor))
  "Displays information on preset at LEVEL (:anchor or :global)."
  (case level
    (:anchor
     (format t "~&=== Anchor Preset ===~%")
     (if (null *anchor-dir*)
         (format t "  No anchor dir set.~%")
         (let ((path (resolve-preset-path :anchor)))
           (if (and path (uiop:file-exists-p path))
               (with-open-file (in path)
                 (let ((p (read in nil nil)))
                   (format t "  Path:  ~a~%  Model: ~a | Loop: ~s~%"
                           path (getf p :model) (getf p :loop))))
               (format t "  (none detected)~%")))))
    (:global
     (format t "~&=== Global Preset ===~%")
     (let ((path (resolve-preset-path :global)))
       (if (and path (uiop:file-exists-p path))
           (with-open-file (in path)
             (let ((p (read in nil nil)))
               (format t "  Path:  ~a~%  Model: ~a | Loop: ~s~%"
                       path (getf p :model) (getf p :loop))))
           (format t "  (none detected)~%"))))
    (t
     (format t "Unknown level: ~s. Use :anchor or :global.~%" level)))
  (values))


;;;; Environment Variables


(defparameter *env-filename* "env.sexp")

(defun apply-env-data (data)
  "Sets environment variables in process from DATA alist."
  (dolist (pair data)
    (when (consp pair)
      (let ((name (string (car pair)))
            (val  (string (cdr pair))))
        (setf (uiop:getenv name) val))))
  (format t "~&Loaded ~a environment variable~:p.~%" (length data))
  data)

(defun resolve-env-dir-path (level)
  "Find the env directory path for the given LEVEL (:anchor or :global)."
  (case level
    (:global (uiop:subpathname
	      (user-homedir-pathname)
	      *apprentice-dir*))
    (:anchor (if *anchor-dir*
		 (uiop:subpathname
		  (uiop:ensure-directory-pathname *anchor-dir*)
		  *apprentice-dir*)
		 nil))))

(defun resolve-env-path (level)
  "Find the env file path for the given LEVEL (:anchor or :global)."
  (let ((env-dir-path (resolve-env-dir-path level)))
    (when env-dir-path
      (uiop:subpathname (uiop:ensure-directory-pathname env-dir-path)
			*env-filename*))))

(defun edit-env (key val &optional (level :anchor))
  "Updates or removes KEY in the env file at LEVEL (:anchor or :global).
   If VAL is NIL, removes KEY."
  (if (and (eq level :anchor) (null *anchor-dir*))
      (progn
        (format t "~&No anchor dir set.~%")
        nil)
      (let* ((dest (resolve-env-path level))
             (data (when (and dest (uiop:file-exists-p dest))
                     (with-open-file (in dest :direction :input)
                       (read in nil nil))))
             (key-str (string key))
             (existing (assoc key-str data :test #'string=))
             (updated (cond
                        ((null val)
                         (remove key-str data :key #'car :test #'string=))
                        (existing
                         (mapcar (lambda (pair)
                                   (if (string= (car pair) key-str)
                                       (cons key-str (string val))
                                       pair))
                                 data))
                        (t
                         (append data (list (cons key-str (string val))))))))
        (when dest
          (ensure-directories-exist dest)
          (with-open-file (out dest :direction :output
                                    :if-exists :supersede
                                    :if-does-not-exist :create)
            (prin1 updated out)))
        updated)))

(defun set-env (key val &optional (level :anchor))
  "Sets environment variable KEY to VAL in the process and persists it to LEVEL (:anchor or :global)."
  (let ((result (edit-env key val level)))
    (when result
      (if val
          (progn
            (setf (uiop:getenv (string key)) (string val))
            (format t "~&Set ~a env variable `~a` to ~a~%" level key (resolve-env-path level)))
          (progn
            (setf (uiop:getenv (string key)) nil)
            (format t "~&Removed ~a env variable `~a` from ~a~%" level key (resolve-env-path level)))))
    result))

(defun load-env (&optional (level :anchor) &key silent)
  "Loads environment variables from file at LEVEL (:anchor or :global)."
  (case level
    (:anchor
     (if (null *anchor-dir*)
         (unless silent (format t "~&No anchor dir set.~%"))
         (let ((anchor-path (resolve-env-path :anchor)))
           (if (and anchor-path (uiop:file-exists-p anchor-path))
               (progn
                 (unless silent (format t "~&Reading env from ~a...~%" anchor-path))
                 (with-open-file (in anchor-path :direction :input)
                   (apply-env-data (read in nil nil))))
               (unless silent (format t "~&No env file found for :anchor.~%"))))))
    (:global
     (let ((global-path (resolve-env-path :global)))
       (if (and global-path (uiop:file-exists-p global-path))
           (progn
             (unless silent (format t "~&Reading env from ~a...~%" global-path))
             (with-open-file (in global-path :direction :input)
               (apply-env-data (read in nil nil))))
           (unless silent (format t "~&No env file found for :global.~%")))))
    (t
     (unless silent (format t "~&Unknown level ~s. Use :anchor or :global.~%" level))))
  nil)

(defun mask-env-value (name val)
  "Masks sensitive values (keys, tokens, secrets)."
  (let ((upper (string-upcase name)))
    (if (or (search "KEY" upper)
            (search "SECRET" upper)
            (search "TOKEN" upper)
            (search "PASSWORD" upper)
            (search "AUTH" upper))
        (let ((len (length val)))
          (if (> len 8)
              (format nil "~a...~a" (subseq val 0 4) (subseq val (- len 4)))
              "********"))
        val)))

(defun list-env (&optional (level :anchor))
  "Displays environment variables saved at LEVEL (:anchor or :global)."
  (case level
    (:anchor
     (format t "~&=== Anchor Environment Variables ===~%")
     (if (null *anchor-dir*)
         (format t "  No anchor dir set.~%")
         (let ((path (resolve-env-path :anchor)))
           (if (and path (uiop:file-exists-p path))
               (with-open-file (in path)
                 (let ((data (read in nil nil)))
                   (if data
                       (dolist (pair data)
                         (format t "  ~24a = ~s~%"
                                 (car pair)
                                 (mask-env-value (car pair) (cdr pair))))
                       (format t "  (empty)~%"))))
               (format t "  (none detected)~%")))))
    (:global
     (format t "~&=== Global Environment Variables ===~%")
     (let ((path (resolve-env-path :global)))
       (if (and path (uiop:file-exists-p path))
           (with-open-file (in path)
             (let ((data (read in nil nil)))
               (if data
                   (dolist (pair data)
                     (format t "  ~24a = ~s~%"
                             (car pair)
                             (mask-env-value (car pair) (cdr pair))))
                   (format t "  (empty)~%"))))
           (format t "  (none detected)~%"))))
    (t
     (format t "Unknown level: ~s. Use :anchor or :global.~%" level)))
  (values))


;;;; Scratch Extensions


(defparameter *scratch-filename* "scratch.lisp")

(defun resolve-scratch-dir-path (level)
  "Find the scratch directory path for the given LEVEL (:anchor or :global)."
  (case level
    (:global (uiop:subpathname
	      (user-homedir-pathname)
	      *apprentice-dir*))
    (:anchor (if *anchor-dir*
		 (uiop:subpathname
		  (uiop:ensure-directory-pathname *anchor-dir*)
		  *apprentice-dir*)
		 nil))))

(defun resolve-scratch-path (level)
  "Find the scratch file path for the given LEVEL (:anchor or :global)."
  (let ((scratch-dir-path (resolve-scratch-dir-path level)))
    (when scratch-dir-path
      (uiop:subpathname (uiop:ensure-directory-pathname scratch-dir-path)
			*scratch-filename*))))

(defun scratch-path (&optional (level :anchor))
  "Returns path to scratch.lisp at LEVEL (:anchor or :global)."
  (resolve-scratch-path level))

(defun compile-scratch (&optional (level :anchor))
  "Compiles and loads scratch.lisp for LEVEL (:anchor or :global)."
  (let ((path (resolve-scratch-path level)))
    (if (and path (uiop:file-exists-p path))
        (handler-case
            (let ((fasl (compile-file path)))
              (load fasl)
              (format t "~&Loaded and compiled ~a scratch extension from ~a~%" level path)
              t)
          (error (e)
            (warn "Could not compile/load scratch (~a): ~a" path e)
            nil))
        nil)))


;;;; Runtime Global Config Restoration


(defun load-global-config (&key (silent t))
  "Restores global preset, environment variables, and scratch extensions at runtime."
  (let ((*standard-output* (if silent (make-broadcast-stream) *standard-output*)))
    (ignore-errors (load-preset :global :silent silent))
    (ignore-errors (load-env :global :silent silent))
    (ignore-errors (compile-scratch :global)))
  (values))


;;;; Anchor Directory Switching


(defun set-anchor-dir (dir)
  "Sets the current anchor directory to DIR and loads its preset, env, and scratch if present."
  (let ((new (expand-dir dir)))
    (save-anchors)
    (setf *anchor-dir* new)
    (add-allowed-dir new)
    (dolist (anchor *anchors*)
      (load-anchor anchor new))
    (load-preset :anchor)
    (load-env :anchor)
    (compile-scratch :anchor)
    new))
