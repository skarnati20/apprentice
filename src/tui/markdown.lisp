;;;; markdown.lisp

(in-package :apprentice)


;;;; Markdown -> Styled Spans Parser


(defun parse-markdown (text)
  (let ((3bmd-code-blocks:*code-blocks* t))
    (3bmd-grammar:parse-doc text)))

(defun parse-markdown-to-spans (text)
  "Parse markdown TEXT into a list of lines, where each line is a list of (text attrs fg) spans."
  (let ((all-lines nil)
        (current-line nil))
    (labels ((emit-span (str &key attrs fg)
               (when (and str (plusp (length str)))
                 (let ((parts (uiop:split-string str :separator '(#\Newline))))
                   (loop for (part . rest) on parts do
                     (when (plusp (length part))
                       (push (list part attrs fg) current-line))
                     (when rest
                       (push (nreverse current-line) all-lines)
                       (setf current-line nil))))))
             (emit-newline ()
               (push (nreverse current-line) all-lines)
               (setf current-line nil))
             (walk-tag (tag body attrs fg in-list)
               (cond
                 ((string= (symbol-name tag) "CODE-BLOCK")
                  (let ((lang (getf body :lang))
                        (content (getf body :content)))
                    (when (and lang (plusp (length lang)))
                      (emit-span (format nil "  [~a]" lang) :attrs '(:dim) :fg :white)
                      (emit-newline))
                    (dolist (line (uiop:split-string (or content "") :separator '(#\Newline)))
                      (emit-span (format nil "  ~a" line) :fg :green)
                      (emit-newline))
                    (emit-newline)))
                 (t
                  (case tag
                    (:heading
                     (let ((level (getf body :level 1))
                           (contents (getf body :contents)))
                       (emit-newline)
                       (emit-span (format nil "~a " (make-string (min (max level 1) 6) :initial-element #\#))
                                  :attrs '(:bold) :fg :cyan)
                       (walk contents '(:bold) :cyan in-list)
                       (emit-newline)
                       (emit-newline)))
                    (:paragraph
                     (walk body attrs fg in-list)
                     (unless in-list
                       (emit-newline)
                       (emit-newline)))
                    (:plain
                     (walk body attrs fg in-list)
                     (unless in-list
                       (emit-newline)))
                    (:strong
                     (walk body (adjoin :bold attrs) fg in-list))
                    (:emph
                     (walk body (adjoin :underline attrs) fg in-list))
                    (:code
                     (walk body attrs :yellow in-list))
                    (:verbatim
                     (dolist (line (uiop:split-string (or (first body) "") :separator '(#\Newline)))
                       (emit-span (format nil "  ~a" line) :fg :green)
                       (emit-newline))
                     (emit-newline))
                    (:bullet-list
                     (dolist (item body)
                       (emit-span "  • " :fg :cyan)
                       (walk (cdr item) attrs fg t)
                       (emit-newline))
                     (emit-newline))
                    (:counted-list
                     (loop for item in body
                           for i from 1 do
                             (emit-span (format nil "  ~d. " i) :fg :cyan)
                             (walk (cdr item) attrs fg t)
                             (emit-newline))
                     (emit-newline))
                    (:block-quote
                     (emit-span "│ " :attrs '(:dim) :fg :cyan)
                     (walk body (adjoin :dim attrs) fg in-list))
                    (:explicit-link
                     (walk (getf body :label) (adjoin :underline attrs) :blue in-list)
                     (when (getf body :source)
                       (emit-span (format nil " (~a)" (getf body :source)) :attrs '(:dim))))
                    (:image
                     (let ((inner (first body)))
                       (when (consp inner)
                         (walk (getf (cdr inner) :label) attrs fg in-list))))
                    (:horizontal-rule
                     (emit-span "────────────────────" :attrs '(:dim))
                     (emit-newline)
                     (emit-newline))
                    (:line-break
                     (emit-newline))
                    (otherwise
                     (walk body attrs fg in-list))))))
             (walk (node attrs fg in-list)
               (cond
                 ((null node) nil)
                 ((stringp node)
                  (emit-span node :attrs attrs :fg fg))
                 ((consp node)
                  (if (symbolp (car node))
                      (walk-tag (car node) (cdr node) attrs fg in-list)
                      (dolist (item node)
                        (walk item attrs fg in-list))))
                 (t
                  (emit-span (format nil "~a" node) :attrs attrs :fg fg)))))
      (handler-case
          (let ((nodes (parse-markdown (string text))))
            (walk nodes nil nil nil)
            (when current-line
              (push (nreverse current-line) all-lines))
            (let ((lines (nreverse all-lines)))
              (loop while (and lines (null (car (last lines))))
                    do (setf lines (butlast lines)))
              lines))
        (error ()
          (mapcar (lambda (l) (list (list l nil nil)))
                  (uiop:split-string (string text) :separator '(#\Newline))))))))
