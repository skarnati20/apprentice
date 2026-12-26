;;;; tui.lisp

(in-package :apprentice)


(defun set-input-bindings (field)
  (crt:bind field #\Rubout #'crt:delete-previous-char)
  (crt:bind field #\Backspace #'crt:delete-previous-char)
  (crt:bind field #\newline #'crt:accept)
  (crt:bind field :escape #'crt:cancel))

(defmacro refresh-elements (ls)
  `(progn
     ,@(loop for l in ls
	     collect `(crt:refresh ,l))))


;;;; Formatting


(defun render-tag-node (tag body out-win &key attrs fg in-list)
  (cond
    ((string= (symbol-name tag) "CODE-BLOCK")
     (let ((lang (getf body :lang))
           (content (getf body :content)))
       (when (and lang (plusp (length lang)))
         (crt:add-string out-win (format nil "  [~a]~%" lang)
                         :attributes '(:dim) :fgcolor :white))
       (dolist (line (uiop:split-string (or content "") :separator '(#\Newline)))
         (crt:add-string out-win (format nil "  ~a~%" line) :fgcolor :green))
       (crt:add-string out-win (format nil "~%"))))
    (t
     (case tag
       (:heading
        (let ((level (getf body :level 1))
              (contents (getf body :contents)))
          (crt:add-string out-win
                          (format nil "~%~a " (make-string (min (max level 1) 6) :initial-element #\#))
                          :attributes '(:bold) :fgcolor :cyan)
          (render-markdown contents out-win :attrs '(:bold) :fg :cyan)
          (crt:add-string out-win (format nil "~%~%"))))

       (:paragraph
        (render-markdown body out-win :attrs attrs :fg fg :in-list in-list)
        (unless in-list
          (crt:add-string out-win (format nil "~%~%"))))

       (:plain
        (render-markdown body out-win :attrs attrs :fg fg :in-list in-list)
        (unless in-list
          (crt:add-string out-win (format nil "~%"))))

       (:strong
        (render-markdown body out-win :attrs (adjoin :bold attrs) :fg fg :in-list in-list))

       (:emph
        (render-markdown body out-win :attrs (adjoin :underline attrs) :fg fg :in-list in-list))

       (:code
        (render-markdown body out-win :attrs attrs :fg :yellow :in-list in-list))

       (:verbatim
        (dolist (line (uiop:split-string (or (first body) "") :separator '(#\Newline)))
          (crt:add-string out-win (format nil "  ~a~%" line) :fgcolor :green))
        (crt:add-string out-win (format nil "~%")))

       (:bullet-list
        (dolist (item body)
          (crt:add-string out-win "  • " :fgcolor :cyan)
          (render-markdown (cdr item) out-win :attrs attrs :fg fg :in-list t)
          (crt:add-string out-win (format nil "~%")))
        (crt:add-string out-win (format nil "~%")))

       (:counted-list
        (loop for item in body
              for i from 1 do
                (crt:add-string out-win (format nil "  ~d. " i) :fgcolor :cyan)
                (render-markdown (cdr item) out-win :attrs attrs :fg fg :in-list t)
                (crt:add-string out-win (format nil "~%")))
        (crt:add-string out-win (format nil "~%")))

       (:block-quote
        (crt:add-string out-win "│ " :attributes '(:dim) :fgcolor :cyan)
        (render-markdown body out-win :attrs (adjoin :dim attrs) :fg fg :in-list in-list))

       (:explicit-link
        (render-markdown (getf body :label) out-win
                         :attrs (adjoin :underline attrs) :fg :blue)
        (when (getf body :source)
          (crt:add-string out-win (format nil " (~a)" (getf body :source))
                          :attributes '(:dim))))

       (:image
        (let ((inner (first body)))
          (when (consp inner)
            (render-markdown (getf (cdr inner) :label) out-win :attrs attrs :fg fg))))

       (:horizontal-rule
        (crt:add-string out-win (format nil "────────────────────~%~%")
                        :attributes '(:dim)))

       (:line-break
        (crt:add-string out-win (format nil "~%")))

       (otherwise
        (render-markdown body out-win :attrs attrs :fg fg :in-list in-list))))))

(defun render-markdown (node out-win &key attrs fg in-list)
  (cond
    ((null node) nil)
    ((stringp node)
     (crt:add-string out-win node :attributes attrs :fgcolor fg))
    ((consp node)
     (if (symbolp (car node))
         (render-tag-node (car node) (cdr node) out-win :attrs attrs :fg fg :in-list in-list)
         (dolist (item node)
           (render-markdown item out-win :attrs attrs :fg fg :in-list in-list))))
    (t
     (crt:add-string out-win (format nil "~a" node) :attributes attrs :fgcolor fg))))

(defun format-model-output (output out-win)
  (let* ((text (cond
                 ((null output) "")
                 ((stringp output) output)
                 (t (format nil "~a" output)))))
    (when (plusp (length text))
      (handler-case
          (let ((nodes (parse-markdown text)))
            (crt:add-string out-win (format nil "~%"))
            (render-markdown nodes out-win))
        (error ()
          (crt:add-string out-win (format nil "~%~a~%" text))))
      (refresh-elements (out-win)))))

(defun status-string ()
  (format nil "Model: ~a | Loop: ~a | Anchor Dir: ~a"
	  (model)
	  (current-loop)
	  *anchor-dir*))


;;;; Input Handling


(defun exported-slash-functions ()
  (let ((fns nil))
    (do-external-symbols (sym :apprentice)
      (when (and (fboundp sym)
		 (not (macro-function sym)))
	(push sym fns)))
    (sort fns #'string< :key #'symbol-name)))

(defun handle-help (&optional (command nil))
  (declare (ignore command))
  nil)

(defun trim-input (input)
  (string-trim '(#\Space #\Tab #\Newline) input))

(defun is-calling-function (input)
  (and (plusp (length input))
       (char= (char input 0) #\/)))

(defun eval-slash-function (line)
  (let* ((line-split (remove "" (uiop:split-string (trim-input line) :separator " ")
                             :test #'string=))
         (fn-name (string-left-trim '(#\/) (first line-split))))
    (multiple-value-bind (fn status)
        (find-symbol (string-upcase fn-name) :apprentice)
      (if (and fn
               (eq status :external)
               (fboundp fn)
               (not (macro-function fn)))
          (apply fn (cdr line-split))
          (error "Unknown function: ~a" fn-name)))))

(defun handle-input (input out-win)
  (when (plusp (length input))
    (format out-win "~%> ~a~%" input)
    (crt:refresh out-win)
    (handler-case
        (let* ((trimmed (trim-input input))
               (is-function (is-calling-function trimmed))
               (result nil)
               (output (with-output-to-string (*standard-output*)
                         (if is-function
                             (setf result (eval-slash-function trimmed))
                             (chat input))))
               (reply (if (and is-function (zerop (length output)))
                          (format nil "~a" result)
                          output)))
          (format-model-output reply out-win))
      (error (e)
        (format out-win "~%[Error: ~a]~%" e)))
    (refresh-elements (out-win))))


;;;; Visual State


(defun update-visual-state (out-win in-win status-win)
  (declare (ignore out-win in-win))
  (crt:clear status-win)
  (crt:add-string status-win (status-string) :y 0 :x 0)
  (refresh-elements (status-win)))


;;;; Main Entrypoint


(defun start-tui ()
  (crt:with-screen (scr :input-echoing nil
                        :cursor-visible t
                        :enable-colors t)
    (let* ((h (crt:height scr))
           (w (crt:width scr))
           (out-win (make-instance 'crt:window
                                   :height (- h 4)
                                   :width w
                                   :position '(0 0)
                                   :enable-scrolling t))
           (in-win (make-instance 'crt:window
                                  :height 1
                                  :width w
                                  :position (list (- h 3) 0)
                                  :enable-function-keys t
                                  :input-blocking t))
	   (status-win (make-instance 'crt:window
				      :height 1
				      :width w
				      :position (list (- h 1) 0))))
      (unwind-protect
	   (progn
	     (crt:draw-hline scr (- h 4) 0 w nil :fgcolor :white :attributes '(:dim))
	     (crt:draw-hline scr (- h 2) 0 w nil :fgcolor :white :attributes '(:dim))
	     
	     (crt:add-string status-win (status-string) :y 0 :x 0)

	     (refresh-elements (scr status-win))
	     (let ((field (make-instance 'crt:field
					 :window in-win
					 :position '(0 2)
					 :width (- w 2)
					 :max-buffer-length 1000)))
	       (set-input-bindings field)
	       (loop
		 (crt:clear in-win)
		 (crt:add-string in-win "> " :y 0 :x 0)
		 (crt:reset field)
		 (let ((accepted (crt:edit field)))
		   (unless accepted (return))
		   (let ((input (crt:value field)))
		     (handle-input input out-win)))
		 (update-visual-state out-win in-win status-win))))
        (close in-win)
        (close out-win)))))
