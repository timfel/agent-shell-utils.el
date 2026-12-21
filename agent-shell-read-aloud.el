;;; agent-shell-read-aloud.el --- Speak the agent's turn-end responses -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Tim Felgentreff

;; Author: Tim Felgentreff
;; URL: https://github.com/timfel/agent-shell-utils
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (agent-shell "0.55.1"))
;; Keywords: tools, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; `agent-shell-read-aloud-mode' speaks an agent's response when its turn
;; ends, using espeak-ng directly (the Speech Dispatcher daemon that
;; spd-say needs has proven flaky here).  Interacting with the buffer
;; while the agent works cancels the read-aloud: once point has moved
;; away from the submitted prompt (typing, editing, moving the cursor,
;; dictating again), the response is no longer spoken.

;;; Code:

(require 'agent-shell)
(require 'agent-shell-utils)

(defgroup agent-shell-read-aloud nil
  "Read agent responses aloud at turn end."
  :group 'agent-shell-utils
  :prefix "agent-shell-read-aloud-")

(defcustom agent-shell-read-aloud-speak-function
  #'agent-shell-read-aloud--default-speak
  "Function that speaks TEXT, or nil to say nothing."
  :type '(choice (const :tag "Nothing" nil) function)
  :group 'agent-shell-read-aloud)

(defvar-local agent-shell-read-aloud--speak-process nil
  "The espeak-ng process currently speaking, so a new turn can interrupt.")

(defun agent-shell-read-aloud--default-speak (text)
  "Have TEXT read aloud without blocking Emacs.

Speaks with espeak-ng directly; a response still being spoken is cut
off, so the newest turn wins."
  (when-let* ((program (or (executable-find "espeak-ng")
                           (executable-find "espeak")
                           (executable-find "spd-say"))))
    (when (process-live-p agent-shell-read-aloud--speak-process)
      (delete-process agent-shell-read-aloud--speak-process))
    (setq-local agent-shell-read-aloud--speak-process
                (start-process "agent-shell-read-aloud" nil program text))))

(defvar-local agent-shell-read-aloud--utterance nil
  "Agent message chunks accumulated for the current turn.")
(defvar-local agent-shell-read-aloud--last nil
  "The most recent response text, for `agent-shell-read-aloud-repeat-last'.")
(defvar-local agent-shell-read-aloud--anchor nil
  "Point of the submitted prompt, or nil once the buffer was touched.")
(defvar-local agent-shell-read-aloud--subscription nil
  "Event subscription token while the mode is on.")

(defun agent-shell-read-aloud--on-event (event)
  "Accumulate the agent's response and speak it when the turn ends."
  (pcase (map-elt event :event)
    ('agent-message-chunk
     (when-let* ((chunk (map-nested-elt event '(:data :text-chunk))))
       (setq-local agent-shell-read-aloud--utterance
                   (concat agent-shell-read-aloud--utterance chunk))))
    ('input-submitted
     (setq-local agent-shell-read-aloud--utterance nil
                 agent-shell-read-aloud--anchor (point)))
    ('turn-complete
     ;; however the turn ended, the accumulated response is spent, even
     ;; if speaking it errors
     (unwind-protect
         (when (equal (map-nested-elt event '(:data :stop-reason)) "end_turn")
           (when-let* ((text (string-trim (or agent-shell-read-aloud--utterance ""))))
             (setq-local agent-shell-read-aloud--last text)
             (when (and agent-shell-read-aloud--anchor
                        (functionp agent-shell-read-aloud-speak-function))
               (funcall agent-shell-read-aloud-speak-function text))))
       (setq-local agent-shell-read-aloud--utterance nil
                   agent-shell-read-aloud--anchor nil)))))

(defun agent-shell-read-aloud--cancel-on-move ()
  "Drop the response to be spoken once point moves away from the prompt."
  (when (and agent-shell-read-aloud--anchor
             (not (= agent-shell-read-aloud--anchor (point))))
    (setq-local agent-shell-read-aloud--anchor nil)))

;;;###autoload
(define-minor-mode agent-shell-read-aloud-mode
  "Read the agent's turn-end responses aloud.

The response is spoken with `agent-shell-read-aloud-speak-function'
(spd-say or espeak-ng by default) when the turn ends.  Interacting with
the buffer while the agent works cancels it: once point has moved away
from the submitted prompt, the response is no longer spoken."
  :lighter " 🔊"
  :group 'agent-shell-read-aloud
  (if agent-shell-read-aloud-mode
      (let ((buffer (current-buffer)))
        (setq-local agent-shell-read-aloud--subscription
                    (agent-shell-subscribe-to
                     :shell-buffer buffer
                     :on-event (lambda (event)
                                 (when (buffer-live-p buffer)
                                   (with-current-buffer buffer
                                     (agent-shell-read-aloud--on-event event))))))
        (add-hook 'post-command-hook
                  #'agent-shell-read-aloud--cancel-on-move nil t))
    (when agent-shell-read-aloud--subscription
      (agent-shell-unsubscribe :subscription agent-shell-read-aloud--subscription)
      (setq-local agent-shell-read-aloud--subscription nil))
    (remove-hook 'post-command-hook #'agent-shell-read-aloud--cancel-on-move t)))

;;;###autoload
(defun agent-shell-read-aloud-repeat-last ()
  "Speak the most recent agent response again.

Speaks what is currently accumulating, else the response of the last
finished turn: a test helper for the audio path that needs no fresh
turn."
  (interactive)
  (let ((text (string-trim (or agent-shell-read-aloud--utterance
                               agent-shell-read-aloud--last
                               ""))))
    (if (string-empty-p text)
        (user-error "No agent response seen in this buffer yet")
      (funcall (or agent-shell-read-aloud-speak-function
                   #'agent-shell-read-aloud--default-speak)
               text))))

(provide 'agent-shell-read-aloud)
;;; agent-shell-read-aloud.el ends here