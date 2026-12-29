;;;; tool.lisp

(in-package :apprentice)


(defstruct tool
  name
  description
  schema
  fn
  (checks nil))


;;;; Tool Logic Handling


(defun run-tool-checks (tool json-response)
  "Ensure pre-defined tool checks for TOOL pass."
  (let* ((checks (tool-checks tool)))
    (loop for check in checks
          collect
          (funcall check json-response))))

(defun run-tool (tool json-response)
  "Run a TOOL with JSON-RESPONSE as input."
  (funcall (tool-fn tool)
           json-response))


;;;; Permission Directories


(defun resolve-path (path)
  (uiop:resolve-symlinks path))

(defun resolve-directory (dir)
  (resolve-path (uiop:ensure-directory-pathname dir)))

(defun is-parent (parent child)
  "True when CHILD resolves to a location inside PARENT. A path that
   cannot be resolved at all counts as outside: checks fail closed."
  (handler-case
      (let ((p (resolve-directory parent))
            (c (resolve-path child)))
        (when (uiop:subpathp c p) t))
    (error () nil)))

(defun is-allowed-path (dirs path)
  (and (uiop:absolute-pathname-p path)
       (some (lambda (root) (is-parent root path)) dirs)
       t))

(defun is-allowed-new-path (dirs path)
  "IS-ALLOWED-PATH for a file that need not exist yet. RESOLVE-PATH
   needs something on disk, so the containing directory is checked."
  (and (uiop:absolute-pathname-p path)
       (is-allowed-path dirs (uiop:pathname-directory-pathname path))))


;;;; Bash Permissions


(defun starts-with-p (string prefix)
  "True when STRING begins with PREFIX."
  (let ((end (length prefix)))
    (and (<= end (length string))
         (string= prefix string :end2 end))))

(defparameter *bash-whitelist*
  '("ls" "cat" "head" "tail" "wc" "pwd" "echo" "printf" "date"
    "which" "type" "env" "printenv" "uname" "whoami" "id"
    "git log" "git status" "git diff" "git show" "git branch"
    "git remote" "git stash list" "git tag"
    "find " "grep " "rg " "ag " "fd " "sed "
    "python " "python3 " "node " "ruby " "perl "
    "pip show" "pip list" "npm list" "cargo metadata"
    "df " "du " "free " "top -bn" "ps "
    "curl -I" "curl --head"
    ;; A trailing space marks a word boundary, so "cp " matches "cp a b"
    ;; but not "cpufetch". rm is left off on purpose.
    "cp " "mv " "mkdir " "touch ")
  "Command prefixes permitted without confirmation.")

(defun is-allowed-bash (command)
  (some (lambda (x) (eq x 't))
	(mapcar
	 (lambda (x) (starts-with-p command x))
	 *bash-whitelist*)))


;;;; Tool Macros


(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun param-schema-form (ptype pdesc)
    "One parameter's schema expanded into JSON."
    (if (consp ptype)
	`(j "type"        ,(string-downcase (symbol-name (first ptype)))
	    "description" ,pdesc
	    "items"       (j "type" ,(string-downcase
				      (symbol-name (second ptype)))))
	`(j "type"        ,(string-downcase (symbol-name ptype))
	    "description" ,pdesc))))

(defmacro deftool (name description params &key checks fn)
  ;; Usage:
  ;;
  ;;   (deftool name
  ;;     "description"
  ;;     ((param type "description")
  ;;      &optional
  ;;      (param type "description"))
  ;;     :checks ((test "message"))
  ;;     :fn form)
  ;;
  ;; NAME         Symbol. The tool's name
  ;; DESCRIPTION  String description sent to the model.
  ;; PARAMS       (NAME TYPE DESCRIPTION) per argument. TYPE is :string,
  ;;              :integer or (:array :string). Those after &optional are
  ;;              not required.
  ;; :CHECKS      (TEST MESSAGE) pairs. When a TEST is false its MESSAGE goes
  ;;              back to the model and :fn does not run.
  ;; :FN          One form, run once every check passes. Its value is the
  ;;              tool's result.
  (let* ((name-string (string-downcase (symbol-name name)))
         (tool-var (intern (format nil "*~:@(~a~)-TOOL*" name)))
         (opt-pos (position '&optional params))
         (required (subseq params 0 opt-pos))
         (all (remove '&optional params))
         (syms (mapcar #'first all))
         (args (gensym "ARGS")))
    (labels ((bind (form)
               `(lambda (,args)
                  (declare (ignorable ,args))
                  (let ,(loop for sym in syms
                              collect `(,sym (s ,args
                                                ,(string-downcase
                                                  (symbol-name sym)))))
                    (declare (ignorable ,args))
                    ,form))))
      `(defparameter ,tool-var
         (make-tool
          :name ,name-string
          :description ,description
          :schema (j "type" "object"
                     ;; Empty alists encode as null, but a schema needs {} and [].
                     "properties"
                     (or (j ,@(loop for (pname ptype pdesc) in all
				    append (list (string-downcase (symbol-name pname))
						 (param-schema-form ptype pdesc))))
                         (make-hash-table))
                     "required"
                     (vector ,@(mapcar (lambda (p) (string-downcase
						    (symbol-name (first p))))
                                       required)))
          :fn ,(bind fn)
          :checks (list ,@(loop for (test msg) in checks
                                collect (bind `(unless ,test ,msg)))))))))
