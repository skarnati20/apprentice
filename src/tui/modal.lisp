;;;; modal.lisp

(in-package :apprentice)


;;;; Modal State, Timing & Locks


(defvar *output-lock* (bt:make-lock "tui-output-lock"))
(defvar *active-modals* nil)
(defparameter *tui-poll-interval-ms* 25
  "Input polling timeout in milliseconds used by the main TUI event loop.")
(defparameter *mouse-scroll-lines* 3
  "Number of lines scrolled per mouse wheel notch.")


;;;; Drawing & Window Helpers


(defun modal-border-style (active-p &optional targeted-p)
  "Return (values color-pair border-attr) for a modal border."
  (values (cond
            (active-p '(:cyan :black))
            (targeted-p '(:yellow :black))
            (t '(:white :black)))
          (if (or active-p targeted-p) '(:bold) '(:dim))))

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

(defun make-modal-window (h w &key (y 0) (x 0) (enable-scrolling nil))
  "Create a Croatoan window configured with standard TUI modal defaults."
  (make-instance 'crt:window
                 :height h
                 :width w
                 :position (list y x)
                 :enable-function-keys t
                 :enable-scrolling enable-scrolling
                 :input-blocking *tui-poll-interval-ms*))

(defmacro with-modal-frame ((win h-var w-var) &body body)
  "Acquire *OUTPUT-LOCK*, clear WIN, bind H-VAR and W-VAR to WIN's dimensions,
   execute BODY, and mark WIN for refresh."
  (let ((w-sym (gensym "WIN")))
    `(let ((,w-sym ,win))
       (when (and ,w-sym (open-stream-p ,w-sym))
         (bt:with-lock-held (*output-lock*)
           (crt:clear ,w-sym)
           (let ((,h-var (or (crt:height ,w-sym) 0))
                 (,w-var (or (crt:width ,w-sym) 0)))
             ,@body)
           (crt:mark-for-refresh ,w-sym))))))


;;;; Modal Struct & Keymaps


(defparameter *global-keymap* (make-instance 'crt:keymap)
  "Shared parent keymap inherited by main workspace modals (Input, Output).")

(defparameter *global-keybind-docs* nil
  "List of (key-spec description) pairs registered on *GLOBAL-KEYMAP*.")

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
  (click-switch-p nil)
  data
  render-fn
  geometry-fn
  (visible-fn nil)
  (on-char-fn nil)
  (on-paste-fn nil))

(defun add-global-binding (keybind fn &optional (description ""))
  "Bind KEYBIND to FN on *GLOBAL-KEYMAP* and record DESCRIPTION for /keybinds."
  (crt:bind *global-keymap* keybind fn)
  (when description
    (setf *global-keybind-docs*
          (append *global-keybind-docs*
                  (list (list keybind description))))))

(defun add-modal-binding (modal keybind fn &optional (description ""))
  (let ((keymap (modal-keymap modal)))
    (crt:bind keymap keybind fn)
    (when description
      (setf (modal-keybind-docs modal)
            (append (modal-keybind-docs modal)
                    (list (list keybind description)))))))

(defun bind-keys (modal key-specs fn &optional (description ""))
  "Bind every key spec in KEY-SPECS on MODAL to FN with DESCRIPTION."
  (dolist (spec key-specs)
    (add-modal-binding modal spec fn description)))


;;;; Modal Queries & Stack Operations


(defun find-modal (id modals)
  (find id modals :key #'modal-id))

(defun current-modal (modals)
  (first modals))

(defun modal-visible-p (modal)
  (and (modal-p modal)
       (or (null (modal-visible-fn modal))
           (funcall (modal-visible-fn modal) modal))))

(defun point-in-modal-p (modal y x)
  "Return T if screen coordinate (Y, X) falls inside MODAL's visible window."
  (let ((win (and (modal-p modal) (modal-window modal))))
    (when (and win (open-stream-p win) (modal-visible-p modal))
      (let ((wy (crt:position-y win))
            (wx (crt:position-x win))
            (wh (crt:height win))
            (ww (crt:width win)))
        (and (<= wy y (1- (+ wy wh)))
             (<= wx x (1- (+ wx ww))))))))

(defun find-modal-at (modals y x)
  "Return the topmost visible modal containing screen coordinate (Y, X), or NIL."
  (find-if (lambda (m) (point-in-modal-p m y x)) modals))

(defun find-clickable-modal-at (modals y x)
  "Return the topmost visible, activatable modal with CLICK-SWITCH-P at (Y, X), or NIL."
  (find-if (lambda (m)
             (and (modal-activatable-p m)
                  (modal-click-switch-p m)
                  (point-in-modal-p m y x)))
           modals))

(defun enable-click-switch-binding (modal)
  "Allow left-clicking on an inactive click-switchable modal to switch focus.
   Clicks on the active modal itself delegate to any existing :BUTTON-1-PRESS handler."
  (setf (modal-click-switch-p modal) t)
  (let ((existing (crt::get-event-handler (modal-keymap modal)
                                          (crt:make-key :name :button-1-press))))
    (add-modal-binding modal :button-1-press
                       (lambda (active modals &optional ev &rest args)
                         (when (typep ev 'crt:mouse-event)
                           (let ((target (find-clickable-modal-at modals
                                                                  (crt:position-y ev)
                                                                  (crt:position-x ev))))
                             (cond
                               ((and target (not (eq target active)))
                                (throw 'modal-action
                                  (list :focus-modal (modal-id target))))
                               ((and existing (functionp existing))
                                (apply existing active modals ev args))))))
                       "Focus clicked modal"))
  modal)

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
