;;;; deploy.lisp

(in-package :apprentice)


;; On macOS, libcurses.dylib lives in Apple's dyld shared cache (not as a
;; standalone file on disk), so skip copying it while still letting Deploy
;; close and reopen it cleanly on boot.
;; On Linux, ncurses is provided by the host system and relies on the host
;; terminfo database, so skip copying it into bin/ as well.
#+(or darwin linux)
(deploy:define-library de.anvi.ncurses:libncursesw
  :dont-deploy t)
