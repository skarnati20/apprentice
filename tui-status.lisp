;;;; tui-status.lisp

(in-package :apprentice)


;;;; Status Modal


(defun status-string ()
  (format nil "Model: ~a | Loop: ~a | C-x o: switch | Anchor: ~a"
          (ignore-errors (model))
          (ignore-errors (current-loop))
          *anchor-dir*))

(defun render-status-window (win active-p)
  (when win
    (crt:clear win)
    (let* ((h (or (crt:height win) 0))
           (w (or (crt:width win) 0))
           (color-pair (if active-p '(:cyan :black) '(:white :black)))
           (border-attr (if active-p '(:bold) '(:dim))))
      ;; Draw colored outline
      (draw-box-outline win " Status " color-pair border-attr)
      ;; Render content inside outline
      (when (and (>= h 3) (>= w 5))
        (let* ((str (status-string))
               (inner-w (- w 4))
               (disp-str (if (> (length str) inner-w) (subseq str 0 inner-w) str)))
          (crt:add-string win disp-str :y 1 :x 2)))
      (crt:refresh win))))

(defun create-status-modal (h w &optional (y 0) (x 0))
  (let* ((win (make-instance 'crt:window
                             :height h
                             :width w
                             :position (list y x)
                             :enable-function-keys t
                             :input-blocking t))
         (modal (make-modal
                 :id :status
                 :window win
                 :text-p nil
                 :activatable-p nil
                 :geometry-fn (lambda (sh sw) (nth-value 2 (compute-layout sh sw)))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (active-p (eq m (current-modal modals))))
                                (when w
                                  (render-status-window w active-p)))))))
    modal))
