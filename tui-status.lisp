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
    (let* ((h (max 3 (or (crt:height win) 3)))
           (w (max 3 (or (crt:width win) 3)))
           (color-pair (if active-p '(:cyan :black) '(:white :black)))
           (border-attr (if active-p '(:bold) '(:dim))))
      ;; Draw colored outline
      (crt:draw-rectangle win 0 0 h w :color-pair color-pair :attributes border-attr)
      (crt:add-string win " Status " :y 0 :x 2 :color-pair color-pair :attributes border-attr)
      ;; Render content inside outline
      (let* ((str (status-string))
             (inner-w (max 1 (- w 4)))
             (disp-str (if (> (length str) inner-w) (subseq str 0 inner-w) str)))
        (crt:add-string win disp-str :y 1 :x 2))
      (crt:refresh win))))

(defun set-status-bindings (modal)
  (add-modal-binding modal (list (code-char 24) #\o)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal #\Tab
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal :escape
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal)))
  (add-modal-binding modal #\q
                     (lambda (&rest args)
                       (declare (ignore args))
                       (throw 'modal-action :switch-modal))))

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
                 :geometry-fn (lambda (sh sw) (declare (ignore sh sw)) (list y x h w))
                 :render-fn (lambda (m scr &optional modals)
                              (declare (ignore scr))
                              (let ((w (modal-window m))
                                    (active-p (eq m (current-modal modals))))
                                (when w
                                  (render-status-window w active-p)))))))
    (set-status-bindings modal)
    modal))
