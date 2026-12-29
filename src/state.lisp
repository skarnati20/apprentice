;;;; state.lisp

(in-package :apprentice)


(defvar *chat-history* nil)
(defvar *allowed-dirs* nil)
(defvar *anchor-dir* nil)
(defvar *anchors* nil)

(defvar *model*)
(defvar *models-list* nil)
(defvar *loop* :standard)
(defvar *loops-list* nil)
(defvar *options* nil)
(defvar *preview-limit* 100)
(defvar *show-tool-calls* t)

(defvar *standard-tools* nil)
(defvar *little-coder-tools* nil)
(defvar *apprentice-tools* nil)

(defvar *subagent-model*)
(defvar *subagent-tools* nil)
(defvar *subagent-loop*)
(defvar *subagent-calls* 0)
(defvar *subagent-report-limit*)
(defvar *subagent-brief-limit*)

;; Used by subagent.lisp, defined in loop.lisp.
(defvar *trace-lock*)
