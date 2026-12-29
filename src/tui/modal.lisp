;;;; modal.lisp

(in-package :apprentice)


;;;; Modal State & Locks


(defvar *output-lock* (bt:make-lock "tui-output-lock"))
(defvar *active-modals* nil)


;;;; Drawing Helpers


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


;;;; Modal Struct & Keymaps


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
  geometry-fn
  (visible-fn nil)
  (on-char-fn nil)
  (on-paste-fn nil))

(defun add-modal-binding (modal keybind fn &optional (description ""))
  (let ((keymap (modal-keymap modal)))
    (crt:bind keymap keybind fn)
    (setf (modal-keybind-docs modal)
          (append (modal-keybind-docs modal)
                  (list (list keybind (or description "")))))))


;;;; Modal Queries & Stack Operations


(defun find-modal (id modals)
  (find id modals :key #'modal-id))

(defun current-modal (modals)
  (first modals))

(defun modal-visible-p (modal)
  (and (modal-p modal)
       (or (null (modal-visible-fn modal))
           (funcall (modal-visible-fn modal) modal))))

(defun push-modal (modal modals)
  (cons modal modals))

(defun pop-modal (modals)
  (when modals
    (let ((top (car modals))
          (rest (cdr modals)))
      (when (and top (modal-window top))
        (ignore-errors (close (modal-window top))))
      (dolist (m rest)
        (when (and m (modal-window m) (modal-visible-p m))
          (ignore-errors (crt:touch (modal-window m)))))
      rest)))

(defun switch-modal-to (id modals)
  (let ((target (find-modal id modals)))
    (if (and target (modal-activatable-p target) (modal-visible-p target))
        (cons target (remove target modals))
        modals)))

(defun cycle-modal (modals)
  (if (or (null modals) (null (cdr modals)))
      modals
      (let ((rotated (append (cdr modals) (list (car modals)))))
        (loop repeat (length rotated)
              until (and (modal-activatable-p (car rotated))
                         (modal-visible-p (car rotated)))
              do (setf rotated (append (cdr rotated) (list (car rotated)))))
        rotated)))

(defun close-modals (modals)
  (dolist (m modals)
    (when (and m (modal-window m))
      (ignore-errors (close (modal-window m))))))


;;;; Window Resizing & Redrawing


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
  "Adapt all modal windows to the current screen size and active layout configuration."
  (let ((sh (max 1 (or (crt:height scr) 1)))
        (sw (max 1 (or (crt:width scr) 1))))
    (bt:with-lock-held (*output-lock*)
      (dolist (modal modals)
        (let ((win (modal-window modal))
              (gfn (modal-geometry-fn modal)))
          (when (and win gfn (open-stream-p win))
            (destructuring-bind (y x h w) (funcall gfn sh sw)
              (resize-window-safely win y x h w)
              (when (modal-visible-p modal)
                (crt:touch win)))))))))

(defun redraw-modals (scr modals)
  (let ((active (current-modal modals)))
    ;; Render inactive visible modals from bottom to top so popups stay on top
    (dolist (modal (reverse modals))
      (when (and (modal-render-fn modal)
                 (not (eq modal active))
                 (modal-visible-p modal))
        (funcall (modal-render-fn modal) modal scr modals)))
    ;; Render active modal last so curses leaves cursor in active window
    (when (and active (modal-render-fn active) (modal-visible-p active))
      (funcall (modal-render-fn active) active scr modals))
    ;; Show cursor only if the active modal is an editing/text pane
    (when (and scr (fboundp 'crt:cursor-visible-p))
      (let ((want-visible (if (and active (modal-text-p active)) t nil)))
        (ignore-errors
          (unless (eq (crt:cursor-visible-p scr) want-visible)
            (setf (crt:cursor-visible-p scr) want-visible)))))
    ;; Atomically flush all marked updates to the screen
    (ignore-errors (crt:refresh-marked))))
