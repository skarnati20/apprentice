;;;; tui.lisp

(in-package :apprentice)


;;;; TUI Abstractions


(defvar *output-lock* (bt:make-lock "tui-output-lock"))


;; Layout & Drawing Helpers


(defun compute-layout (sh sw)
  "Compute (values output-geom input-geom status-geom), each as (y x h w),
   fitting strictly inside SH x SW."
  (let* ((sh (max 1 (or sh 1)))
         (sw (max 1 (or sw 1)))
         (status-h 1)
         (input-h 1)
         (output-h 1))
    (cond
      ((>= sh 9)
       (setf status-h 3
             input-h 3
             output-h (- sh 6)))
      ((>= sh 3)
       (setf status-h (min 3 (max 1 (floor sh 3)))
             input-h (min 3 (max 1 (floor (- sh status-h) 2)))
             output-h (- sh status-h input-h)))
      (t
       (setf output-h sh
             input-h sh
             status-h sh)))
    (let ((out-y 0)
          (in-y (if (>= sh 3) output-h 0))
          (st-y (if (>= sh 3) (+ output-h input-h) 0)))
      (values (list out-y 0 output-h sw)
              (list in-y 0 input-h sw)
              (list st-y 0 status-h sw)))))

(defun draw-box-outline (win title color-pair border-attr)
  "Draw a bordered rectangle around WIN with an optional TITLE, safely bounded to WIN's size."
  (let ((h (or (crt:height win) 0))
        (w (or (crt:width win) 0)))
    (when (and (>= h 2) (>= w 2))
      (crt:draw-rectangle win 0 0 h w :color-pair color-pair :attributes border-attr)
      (when (and title (>= w 5))
        (let* ((max-title (- w 4))
               (disp-title (if (> (length title) max-title)
                               (subseq title 0 max-title)
                               title)))
          (crt:add-string win disp-title :y 0 :x 2
                          :color-pair color-pair :attributes border-attr))))))


;; Modals


(defun make-modal-keymap (&optional (parent nil))
  (if parent
      (make-instance 'crt:keymap :parent parent)
      (make-instance 'crt:keymap)))

(defstruct modal
  id
  window
  (keymap (make-modal-keymap))
  (keybind-docs nil)
  (text-p nil)
  (activatable-p t)
  data
  render-fn
  geometry-fn)

(defun add-modal-binding (modal keybind fn &optional (description ""))
  (let ((keymap (modal-keymap modal)))
    (crt:bind keymap keybind fn)
    (setf (modal-keybind-docs modal)
          (append (modal-keybind-docs modal)
                  (list (list keybind (or description "")))))))

(defun find-modal (id modals)
  (find id modals :key #'modal-id))

(defun current-modal (modals)
  (first modals))

(defun push-modal (modal modals)
  (cons modal modals))

(defun pop-modal (modals)
  (when modals
    (let ((top (car modals))
          (rest (cdr modals)))
      (when (and top (modal-window top))
        (ignore-errors (close (modal-window top))))
      (dolist (m rest)
        (when (and m (modal-window m))
          (ignore-errors (crt:touch (modal-window m)))))
      rest)))

(defun switch-modal-to (id modals)
  (let ((target (find-modal id modals)))
    (if (and target (modal-activatable-p target))
        (cons target (remove target modals))
        modals)))

(defun cycle-modal (modals)
  (if (or (null modals) (null (cdr modals)))
      modals
      (let ((rotated (append (cdr modals) (list (car modals)))))
        (loop repeat (length rotated)
              until (modal-activatable-p (car rotated))
              do (setf rotated (append (cdr rotated) (list (car rotated)))))
        rotated)))

(defun close-modals (modals)
  (dolist (m modals)
    (when (and m (modal-window m))
      (ignore-errors (close (modal-window m))))))

(defun resize-window-safely (win y x h w)
  "Safely resize and reposition WIN to (Y X H W) without failing ncurses bounds checks."
  (let ((h (max 1 h))
        (w (max 1 w))
        (y (max 0 y))
        (x (max 0 x)))
    (crt:resize win 1 1)
    (crt:move-window win y x)
    (setf (crt:geometry win) (list y x h w))))

(defun resize-modals (scr modals)
  "Adapt all modal windows to the current screen size after a terminal resize."
  (let ((sh (max 1 (or (crt:height scr) 1)))
        (sw (max 1 (or (crt:width scr) 1))))
    (bt:with-lock-held (*output-lock*)
      (crt:clear scr :redraw t)
      (crt:mark-for-refresh scr)
      (dolist (modal modals)
        (let ((win (modal-window modal))
              (gfn (modal-geometry-fn modal)))
          (when (and win gfn)
            (destructuring-bind (y x h w) (funcall gfn sh sw)
              (resize-window-safely win y x h w)
              (crt:touch win))))))))

(defun redraw-modals (scr modals)
  (let ((active (current-modal modals)))
    ;; Render inactive modals first
    (dolist (modal modals)
      (when (and (modal-render-fn modal)
                 (not (eq modal active)))
        (funcall (modal-render-fn modal) modal scr modals)))
    ;; Render active modal last so curses leaves cursor in active window
    (when (and active (modal-render-fn active))
      (funcall (modal-render-fn active) active scr modals))))


;; Orchestration


(defparameter *pending-keymap* nil)

(defun key-named-p (key name)
  (or (eq key name)
      (and (crt:key-p key)
           (eq (crt:key-name key) name))))

(defun resize-key-p (key)
  (key-named-p key :resize))

(defun enable-bracketed-paste ()
  "Enable terminal bracketed paste mode and register :paste-start / :paste-end keys."
  (ignore-errors
    (crt:define-function-key (crt:make-key :name :paste-start)
                             (format nil "~c[200~~" #\Escape))
    (crt:define-function-key (crt:make-key :name :paste-end)
                             (format nil "~c[201~~" #\Escape)))
  (ignore-errors
    (format *standard-output* "~c[?2004h" #\Escape)
    (finish-output *standard-output*)))

(defun disable-bracketed-paste ()
  "Disable terminal bracketed paste mode on TUI exit."
  (ignore-errors
    (format *standard-output* "~c[?2004l" #\Escape)
    (finish-output *standard-output*)))

(defun read-bracketed-paste (win)
  "Read characters from WIN until :paste-end arrives, normalizing CR/CRLF to LF."
  (with-output-to-string (out)
    (let ((prev-cr nil))
      (loop for ev = (crt:get-wide-event win)
            while ev
            for k = (if (typep ev 'crt:event) (crt:event-key ev) ev)
            until (key-named-p k :paste-end)
            do (cond
                 ((characterp k)
                  (cond
                    ((char= k #\Return)
                     (write-char #\Newline out)
                     (setf prev-cr t))
                    ((char= k #\Newline)
                     (unless prev-cr
                       (write-char #\Newline out))
                     (setf prev-cr nil))
                    ((or (graphic-char-p k) (char= k #\Tab))
                     (write-char k out)
                     (setf prev-cr nil))
                    (t
                     (setf prev-cr nil))))
                 ((or (key-named-p k :enter) (key-named-p k :return))
                  (write-char #\Newline out)
                  (setf prev-cr nil))
                 (t
                  (setf prev-cr nil)))))))

(defun find-handler-for-key (keymap key)
  (let* ((target-map (or *pending-keymap* keymap))
         (key-spec (if (keywordp key) (crt:make-key :name key) key))
         (handler (or (crt::get-event-handler target-map key-spec)
                      (and (characterp key)
                           (crt::get-event-handler target-map key)))))
    (cond
      ((typep handler 'crt:keymap)
       (setf *pending-keymap* handler)
       :prefix)
      (handler
       (setf *pending-keymap* nil)
       handler)
      (t
       (setf *pending-keymap* nil)
       nil))))

(declaim (ftype function
                input-insert-char
                input-insert-paste
                create-input-modal
                create-output-modal
                create-status-modal
                stop-current-processing))

(defun dispatch-event (scr active modals)
  (let* ((win (modal-window active))
         (ev (crt:get-wide-event (or win scr))))
    (when ev
      (let ((key (if (typep ev 'crt:event) (crt:event-key ev) ev)))
        (when key
          (cond
            ((resize-key-p key)
             (resize-modals scr modals))
            ((key-named-p key :paste-start)
             (let ((pasted (read-bracketed-paste (or win scr))))
               (when (and (eq (modal-id active) :input)
                          (plusp (length pasted)))
                 (input-insert-paste active pasted))))
            (t
             (let ((handler (find-handler-for-key (modal-keymap active) key)))
               (cond
                 ((eq handler :prefix)
                  nil)
                 (handler
                  (funcall handler active modals))
                 ((and (eq (modal-id active) :input)
                       (characterp key)
                       (graphic-char-p key))
                  (input-insert-char active key))
                 (t nil))))))))))

(defun run-loop (scr modals)
  (unwind-protect
       (catch 'tui-exit
         (handler-case
             (progn
               (redraw-modals scr modals)
               (loop
                 (let ((active (current-modal modals)))
                   (unless active (return))
                   (let ((action (catch 'modal-action
                                   (dispatch-event scr active modals))))
                     (cond
                       ((eq action :exit)
                        (return))
                       ((eq action :switch-modal)
                        (setf modals (cycle-modal modals)))
                       ((and (consp action) (eq (car action) :push-modal))
                        (let ((new-modal (funcall (second action) scr modals)))
                          (when (and new-modal (not (find-modal (modal-id new-modal) modals)))
                            (setf modals (push-modal new-modal modals)))))
                       ((consp action)
                        (setf modals action))
                       (t nil))))
                 (redraw-modals scr modals)))
           #+sbcl (sb-sys:interactive-interrupt () nil)))
    (disable-bracketed-paste)
    (ignore-errors (crt:set-mouse-event nil))
    (stop-current-processing modals)
    (close-modals modals)))


;;;; Current TUI Configuration


(defparameter *global-keymap* (make-instance 'crt:keymap))

(defun set-global-keymap ()
  (setf (crt:bindings *global-keymap*) nil))

(set-global-keymap)


;;;; Main Entrypoint


(defun init-modals (scr)
  (let ((sh (max 1 (or (crt:height scr) 1)))
        (sw (max 1 (or (crt:width scr) 1))))
    (multiple-value-bind (out-geom in-geom status-geom) (compute-layout sh sw)
      (destructuring-bind (out-y out-x out-h out-w) out-geom
        (destructuring-bind (in-y in-x in-h in-w) in-geom
          (destructuring-bind (st-y st-x st-h st-w) status-geom
            (let ((out-modal (create-output-modal out-h out-w out-y out-x))
                  (in-modal (create-input-modal in-h in-w in-y in-x))
                  (status-modal (create-status-modal st-h st-w st-y st-x)))
              (list in-modal out-modal status-modal))))))))

(defun start-tui ()
  (crt:with-screen (scr :input-echoing nil
                        :cursor-visible t
                        :enable-colors t)
    (ignore-errors (crt:set-mouse-event nil))
    (enable-bracketed-paste)
    (run-loop scr (init-modals scr))))
