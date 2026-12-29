;;;; definitions.lisp

(in-package :apprentice)

;; Runtime callbacks defined in loop/loop.lisp and subagent/subagent.lisp.
(declaim (ftype function resolve-loop run-subagents))


;;;; Text & Edit Helpers


(defun count-subseq (needle haystack)
  "How many non-overlapping times NEEDLE occurs in HAYSTACK. An empty
   NEEDLE counts as zero rather than looping forever."
  (if (zerop (length needle))
      0
      (loop with count = 0
	    with start = 0
	    for pos = (search needle haystack :start2 start)
	    while pos
	    do (incf count)
	       (setf start (+ pos (length needle)))
	    finally (return count))))

(defun file-lines (string)
  "Splits STRING into lines by new-line."
  (let ((parts (uiop:split-string string :separator (list #\Newline))))
    (if (and (> (length parts) 1)
	     (string= (car (last parts)) ""))
	(values (butlast parts) t)
	(values parts nil))))

(defun numbered-window (lines from to)
  "LINES from FROM to TO, inclusive and 1-based, numbered exactly as the
   READ tool numbers them so the two can be read side by side."
  (let* ((n  (length lines))
	 (lo (max 1 from))
	 (hi (min to n)))
    (if (> lo hi)
	""
	(format nil "~{~a~^~%~}"
		(loop for line in (subseq lines (1- lo) hi)
		      for i from lo
		      collect (format nil "~5d~a~a" i #\Tab line))))))


;;;; Standard Tool Definitions


(deftool grep
  "Search for a regular expression pattern in files under a directory. Returns matching lines prefixed with file path and line number."
  ((pattern :string "The regular expression to search for")
   (path    :string "Directory or file to search in")
   &optional
   (glob    :string "Optional filename filter, e.g. *.lisp"))
  :checks (((is-allowed-path *allowed-dirs* path)
	    (format nil "Not allowed to access this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*))))
  :fn (run-argv (append (list "grep" "-rn")
                        (when glob (list "--include" glob))
                        (list "-e" pattern path))
                :empty "(no matches found)"))

(deftool read
  "Read the contents of a file, with line numbers prefixed."
  ((path :string "Absolute path to the file to read")
   &optional
   (offset :integer "1-based line to start from, default 1")
   (limit  :integer "Maximum lines to read, default 2000"))
  :checks (((is-allowed-path *allowed-dirs* path)
	    (format nil "Not allowed to access this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*))))
  :fn (let ((start (or offset 1)) (n (or limit 2000)))
        (with-open-file (in path :external-format :utf-8)
          (loop for i from 1
                for line = (read-line in nil)
                while (and line (< (- i start) n))
                when (>= i start)
                  collect (format nil "~5d~a~a" i #\Tab line) into out
                finally (return (format nil "~{~a~^~%~}" out))))))

(deftool write
  "Write text to a file, creating it or overwriting it entirely."
  ((path    :string "Absolute path of the file to write")
   (content :string "Full text to write to the file"))
  :checks (((is-allowed-new-path *allowed-dirs* path)
	    (format nil "Not allowed to edit at this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*))))
  :fn (progn
        (with-open-file (out path :direction :output :if-exists :supersede
                                  :if-does-not-exist :create :external-format :utf-8)
          (write-string content out))
        (format nil "Wrote ~a line~:p to ~a" (length (file-lines content)) path)))

(deftool bash
  "Run a shell command in the repository directory. Returns combined stdout and stderr."
  ((command :string "The shell command to run"))
  :checks (((first *allowed-dirs*) "No allowed directory is configured"))
  :fn (multiple-value-bind (out err code)
          (uiop:run-program (list "/bin/sh" "-c" command)
                            :output '(:string :stripped t)
                            :error-output '(:string :stripped t)
                            :ignore-error-status t
                            :directory (resolve-directory (first *allowed-dirs*)))
        (if (and (zerop code) (string= err ""))
            (if (string= out "") "(no output)" out)
            (format nil "~@[~a~%~]~@[~a~%~]exit status: ~a"
                    (and (string/= out "") out)
                    (and (string/= err "") err)
                    code))))


;;;; Lisp Eval Tool


(deftool eval-lisp
  "Evaluate a Common Lisp expression in the live Apprentice environment. Use this to inspect
   variables, discover symbols with apropos, test functions, or evaluate scratch files."
  ((form :string "The Common Lisp S-expression string to evaluate"))
  :fn (let ((*package* (find-package :apprentice))
	    (out (make-string-output-stream)))
	(handler-case
	    (let* ((sexp (with-input-from-string (in form) (read in)))
		   (result (let ((*standard-output* out))
			     (eval sexp)))
		   (printed (get-output-stream-string out)))
	      (format nil "~@[Output:~%~a~%~]Result: ~s"
                      (and (plusp (length printed)) printed)
                      result))
	  (error (e)
	    (format nil "Evaluation error: ~a" e)))))


;;;; Web Tools


(defparameter *exa-endpoint* "https://api.exa.ai/search")

(defun lisp-to-verbatim-json-string (data)
  "Key symbols emitted exactly as named, for APIs wanting literal
   camelCase: the default encoder downcases numResults. Only safe for
   hand-built alists, never for anything cl-json decoded."
  (with-output-to-string (s)
    (let ((json:*lisp-identifier-name-to-json* #'string))
      (json:encode-json data s))))

(defun format-search-result (r)
  "One Exa result as title, url, then its highlight excerpts."
  (format nil "~a~%~a~%~{~a~^~%~}"
	  (s r "title") (s r "url") (s r "highlights")))

(deftool web-search
  "Search the web using the Exa search API. Returns results with title, URL, and highlights."
  ((query :string "The search query")
   &optional
   (limit :integer "Maximum number of results to return, default 5")
   (mode  :string "Search type: auto, fast, instant, deep-lite, deep, or deep-reasoning. Default auto."))
  :checks (((uiop:getenv "EXA_API_KEY") "EXA_API_KEY environment variable is not set"))
  :fn (let* ((body (lisp-to-verbatim-json-string
		    (j "query" query
		       "type" (or mode "auto")
		       "numResults" (or limit 5)
		       "contents" (j "highlights" t))))
	     (raw (run-argv (list "curl" "-s" *exa-endpoint*
				  "-H" (format nil "x-api-key: ~a"
					       (uiop:getenv "EXA_API_KEY"))
				  "-H" "Content-Type: application/json"
				  "--data-binary" "@-")
			    :input body
			    :limit most-positive-fixnum))
	     (results (s (json:decode-json-from-string raw) "results")))
	(if results
	    (truncate-output
	     (format nil "~{~a~^~%~%~}" (mapcar #'format-search-result results))
	     6000)
	    raw)))


;;;; Little Coder Tools


(deftool little-coder-write
  "Write text to a new file. Does not work with existing files. To edit, use an edit tool."
  ((path    :string "Absolute path of the file to write")
   (content :string "Full text to write to the file"))
  :checks (((is-allowed-new-path *allowed-dirs* path)
	    (format nil "Not allowed to edit at this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*)))
	   ((not (uiop:file-exists-p path)) "Not allowed to write to existing file. Use an edit tool instead."))
  :fn (progn
	(with-open-file (out path :direction :output
				  :if-exists :error
				  :if-does-not-exist :create :external-format :utf-8)
	  (write-string content out))
	(format nil "Wrote ~a lines to ~a" (1+ (count #\Newline content)) path)))

(deftool little-coder-edit
  "Edits text of an existing file. To write a new file, use the write tool."
  ((path         :string "Absolute path of the file to write")
   (start-offset :integer "First character in the file to overwrite")
   (end-offset   :integer "Last character in the file to overwrite")
   (content      :string "Content to insert when overwriting file section between START-LINE and END-LINE"))
  :checks (((is-allowed-path *allowed-dirs* path)
	    (format nil "Not allowed to edit at this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*)))
	   ((uiop:file-exists-p path)
	    "File does not exist. To write a new file, use the write tool.")
	   ((<= start-offset end-offset) "END-OFFSET cannot be less than START-OFFSET"))
  :fn (let* ((original (uiop:read-file-string path :external-format :utf-8))
             (len (length original)))
	(cond
          ((> start-offset len)
           (format nil "START-OFFSET ~a is past end of file (~a characters)"
                   start-offset len))
          ((> end-offset len)
           (format nil "END-OFFSET ~a is past end of file (~a characters)"
                   end-offset len))
          (t
           (let ((new (concatenate 'string
                                   (subseq original 0 start-offset)
                                   content
                                   (subseq original end-offset))))
             (with-open-file (out path :direction :output
                                       :if-exists :supersede
                                       :external-format :utf-8)
               (write-string new out))
             (format nil "Replaced ~a characters with ~a characters in ~a"
                     (- end-offset start-offset) (length content) path))))))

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

(deftool little-coder-bash
  "Run a shell command in the repository directory. Returns combined stdout and stderr."
  ((command :string "The shell command to run"))
  :checks (((first *allowed-dirs*) "No allowed directory is configured")
	   ((is-allowed-bash command)
	    (format nil "Not an allowed command. These are allowed commands: ~a"
		    (format nil "~{~A~^, ~}" *bash-whitelist*))))
  :fn (multiple-value-bind (out err code)
          (uiop:run-program (list "/bin/sh" "-c" command)
                            :output '(:string :stripped t)
                            :error-output '(:string :stripped t)
                            :ignore-error-status t
                            :directory (resolve-directory (first *allowed-dirs*)))
        (if (and (zerop code) (string= err ""))
            (if (string= out "") "(no output)" out)
            (format nil "~@[~a~%~]~@[~a~%~]exit status: ~a"
                    (and (string/= out "") out)
                    (and (string/= err "") err)
                    code))))


;;;; Anchor Tools


(defun path-relative-parts (path root)
  "PATH split into its component strings, relative to ROOT when PATH
   falls under it, otherwise as an absolute list of parts."
  (let* ((rel (or (ignore-errors (uiop:enough-pathname path root)) path))
	 (namestring (uiop:native-namestring rel)))
    (remove "" (uiop:split-string namestring :separator "/\\")
	    :test #'string=)))

(defun add-path-to-tree (tree parts)
  "TREE is an alist of (name . subtree), subtree NIL for files. Inserts
   PARTS (a list of path components) into it, returning the new alist."
  (if (null parts)
      tree
      (let* ((name (first parts))
	     (rest (rest parts))
	     (entry (assoc name tree :test #'string=)))
	(if entry
	    (progn
	      (setf (cdr entry) (add-path-to-tree (cdr entry) rest))
	      tree)
	    (append tree (list (cons name (add-path-to-tree nil rest))))))))

(defun paths-to-tree (paths root)
  "An alist tree (see ADD-PATH-TO-TREE) built from PATHS, made relative
   to ROOT when possible."
  (let ((tree nil))
    (dolist (path paths tree)
      (setf tree (add-path-to-tree tree (path-relative-parts path root))))))

(defun format-tree (tree &optional (prefix ""))
  "TREE (see PATHS-TO-TREE) as a directory-listing string, using the
   usual box-drawing branches."
  (with-output-to-string (out)
    (loop for (entry . rest) on tree
	  for name = (car entry)
	  for subtree = (cdr entry)
	  for last = (null rest)
	  do (format out "~a~a~a~%" prefix (if last "└── " "├── ") name)
	     (when subtree
	       (write-string
		(format-tree subtree (concatenate 'string prefix (if last "    " "│   ")))
		out)))))

(deftool file-tree
  "Show the directory structure of an indexed directory as a tree. Tool only works if the file-tree anchor is enabled for this directory."
  ()
  :checks (((gethash 'paths (anchor-bindings *file-tree-anchor*))
	    "The file tree index is empty or not enabled for this directory."))
  :fn (let* ((paths (gethash 'paths (anchor-bindings *file-tree-anchor*)))
	     (root (or *anchor-dir* ""))
	     (tree (paths-to-tree paths root)))
	(truncate-output (format-tree tree) 6000)))

(deftool dense-vector-search
  "Search indexed files by meaning rather than exact text. Returns the most relevant chunks as path with a similarity score. Tool only works if an anchor directory is defined."
  ((query :string "What to look for, described in plain language")
   &optional
   (limit :integer "Maximum number of passages to return, default 5"))
  :checks (((gethash 'entries (anchor-bindings *dense-vector-search-anchor*))
	    "The dense vector index is empty or not enabled for this directory."))
  :fn (let* ((entries (gethash 'entries (anchor-bindings *dense-vector-search-anchor*)))
	     (query-vec (create-embedding query))
	     (scored (sort (mapcar (lambda (e)
				     (cons (dot-product query-vec (cdr e))
					   (car e)))
				   entries)
			   #'> :key #'car))
	     (top (subseq scored 0 (min (or limit 5) (length scored)))))
	(truncate-output
	 (format nil "~{~a~^~%~%~}" (mapcar #'format-chunk-result top))
	 6000)))


;;;; Sub-Agent Tools


(deftool subagent
  "Delegate work to subagents that can read, write and edit files and run shell commands. Pass a list of tasks: they run at the same time and come back together. Each subagent starts with no memory of this conversation, so give it everything it needs."
  ((tasks (:array :string) "One complete, self-contained instruction per subagent")
   &optional
   (turns :integer "How many turns each subagent may take before it must answer with whatever it has"))
  :checks ((*subagent-model* "No subagent model is configured.")
	   ((resolve-loop *subagent-loop*)
	    (format nil "Unknown subagent loop ~s." *subagent-loop*)))
  :fn (run-subagents tasks *subagent-report-limit* turns))

(deftool subagent-brief
  "Delegate work to subagents that can read, write and edit files and run shell commands. Pass a list of tasks: they run at the same time and come back together. Each subagent starts with no memory of this conversation, so give it everything it needs. Each reply is cut short after a small number of characters, so ask for brief reports."
  ((tasks (:array :string) "One complete, self-contained instruction per subagent")
   &optional
   (turns :integer "How many turns each subagent may take before it must answer with whatever it has"))
  :checks ((*subagent-model* "No subagent model is configured.")
	   ((resolve-loop *subagent-loop*)
	    (format nil "Unknown subagent loop ~s." *subagent-loop*)))
  :fn (run-subagents tasks *subagent-brief-limit* turns))


;;;; Apprentice Tools


(deftool apprentice-replace
  "Replace an exact piece of text in a file. Quote the old text exactly as it appears, indentation included, and give enough of the surrounding lines that it occurs only once in the file. Use it to change lines, to add lines (quote a nearby line and write it back with your addition beside it), and to delete lines (leave the new text empty)."
  ((path :string "Absolute path of the file to edit")
   (old  :string "The exact text to replace, copied character for character out of the file, with its indentation and without the line numbers the read tool prints. It must occur exactly once")
   (new  :string "The text to put in its place. Leave it empty to delete the old text"))
  :checks (((is-allowed-path *allowed-dirs* path)
	    (format nil "Not allowed to edit at this path. Allowed dirs: ~a"
		    (format nil "~{~A~^, ~}" *allowed-dirs*)))
	   ((uiop:file-exists-p path)
	    "File does not exist. To write a new file, use the write tool.")
	   ((string/= old "") "The old text cannot be empty."))
  :fn (let* ((original (uiop:read-file-string path :external-format :utf-8))
	     (hits     (count-subseq old original)))
	(cond
	  ((zerop hits)
	   "That text does not appear in the file. Copy it exactly as the read tool shows it, keeping the indentation and leaving out the line numbers.")
	  ((> hits 1)
	   (format nil "That text appears ~a times, so it is ambiguous. Quote more of the lines around it until it occurs only once."
		   hits))
	  (t
	   (let* ((pos    (search old original))
		  (result (concatenate 'string
				       (subseq original 0 pos)
				       new
				       (subseq original (+ pos (length old)))))
		  (line   (1+ (count #\Newline original :end pos)))
		  (added  (if (string= new "") 0 (length (file-lines new)))))
	     (with-open-file (out path :direction :output
				       :if-exists :supersede
				       :external-format :utf-8)
	       (write-string result out))
	     (format nil "Replaced the text at line ~a of ~a with ~a line~:p. ~
			  It now reads:~%~a"
		     line path added
		     (numbered-window (file-lines result)
				      (- line 3)
				      (+ line added 2))))))))
