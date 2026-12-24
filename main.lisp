(defpackage :lemetnal
  (:use :cl :lem :lem-elisp-mode :lem/buffer/internal :lem-core :lemetnal/utils))

(in-package :lemetnal)

;; so we dont have to use `define-command' explicitly
(defmacro cmd (&body body)
  (let ((name (gensym "lambda-command-")))
    `(progn
       (define-command ,name () () ,@body)
       ',name))) ;; return the generated command name

;; no tab bar at the top (M-x toggle-tabbar brings it back for a session)
(setf lem/tabbar:*enable-tabbar-on-startup* nil)
;; sdl3: no project tree, top bars or minimap (saved settings, so only written once)
(dolist (key '(:sdl3-project-panel :sdl3-titlebar :sdl3-tabbar :sdl3-toolbar :sdl3-minimap))
  (when (lem:config key t)
    (setf (lem:config key) nil)))
;; steady cursor
(defmethod lem-if:cursor-blink-off-p :around (implementation) nil)
;; more customizations
(setf *splash-function* nil)

(defun hide-single-frame-tab-bar ()
  "without its pane tabs the sdl3 frontend shows the frame tab bar even for one frame."
  (when (eq :sdl3 (lem-core::implementation-name (implementation)))
    (setf (variable-value 'lem/frame-multiplexer:frame-multiplexer-hide-single-frame :global) t)))

;; hooks run from high weight to low, so -1 comes after the frontend's hook, which shows the bar
(add-hook *after-init-hook* 'hide-single-frame-tab-bar -1)

(setf lem-core::*default-prompt-gravity* :bottom-display)
(setf lem/prompt-window::*prompt-completion-window-gravity* :horizontally-above-window)
(setf lem/prompt-window::*fill-width* t)
(setf lem/transient:*transient-popup-delay* 0)

;; C-h is initially bound to delete-previous-char
(defvar *help-keymap*
  (make-keymap :description '*my-help-keymap*)
  "keymap for help commands.")
(define-keys *help-keymap*
  ("b" 'describe-bindings)
  ("k" 'describe-key)
  ("A" 'lem-lisp-mode:lisp-apropos)
  ("a" 'lem-lisp-mode/internal::lisp-search-symbol)
  ("c" 'apropos-command)
  ("p" 'lem-lisp-mode:lisp-apropos-package)
  ("f" 'lem-lisp-mode:lisp-describe-symbol))

(defvar *frame-keymap*
  (make-keymap :description '*frame-multiplexer-keymap*)
  "keymap for commands related to the frame-multiplexer.")
(define-key *frame-keymap* "c" 'frame-multiplexer-create-with-new-buffer-list)
(define-key *frame-keymap* "d" 'frame-multiplexer-delete)
(define-key *frame-keymap* "p" 'frame-multiplexer-prev)
(define-key *frame-keymap* "n" 'frame-multiplexer-next)
(define-key *frame-keymap* "r" 'frame-mulitplexer-rename)

(defvar *window-keymap*
  (make-keymap :description '*my-window-keymap*)
  "keymap for window related commands.")

;; relative line numbers
(lem/line-numbers:toggle-line-numbers)
(setf lem/line-numbers:*relative-line* t)
;; allow more completion candidates before truncating
(setf lem/completion-mode::*limit-number-of-items* 1000)

;; buffer-related keys
(defun kill-buffer-confirming (buffer)
  (when (or (not (buffer-filename buffer))
            (not (buffer-modified-p buffer))
            (prompt-for-y-or-n-p (format nil "~a is modified, kill anyway" (buffer-name buffer))))
    (kill-buffer buffer)
    t))
(define-command my-kill-current-buffer () ()
  (kill-buffer-confirming (current-buffer)))
(define-command my-kill-current-buffer-and-window () ()
  (when (kill-buffer-confirming (current-buffer))
    (lem-core/commands/window:delete-active-window)))

(define-keys lem/completion-mode::*completion-mode-keymap*
  ;; to make space not close completion in the minibuffer
  ("Space" (cmd
             (if (lem/prompt-window::current-prompt-window)
                 (lem/completion-mode::completion-self-insert)
                 (lem/completion-mode::completion-insert-space-and-cancel)))))

(define-command fp-find-file () ()
  "find-file with backspace bound to up-directory."
  (let ((keys (make-keymap)))
    (define-key keys "Backspace" 'fp-up-directory)
    (with-special-keymap (keys)
      (call-command 'find-file (universal-argument-of-this-command)))))
(define-command fp-up-directory () ()
  "Delete the last path segment in file prompt."
  (alexandria:when-let*
      ((pwindow (lem/prompt-window::current-prompt-window))
       (wstring (and pwindow (lem/prompt-window::get-input-string))))
    (lem/prompt-window::replace-prompt-input
     (ignore-errors
       (let* ((trimmed (str:trim-right wstring :char-bag '(#\/ )))
              (endp (1+ (position #\/ trimmed :from-end t :test #'char-equal))))
         (subseq trimmed 0 endp))))
    (lem/completion-mode::completion-end)
    (ignore-errors (lem/prompt-window::prompt-completion))))

;; lisp-mode shows eval results (M-:) as a sticky popup that skips *Messages*, keep them in *Messages2*
(sb-ext:without-package-locks
  (defun lem-lisp-mode/internal::display-message (control-string &rest format-arguments)
    (let ((string (apply #'format nil control-string format-arguments)))
      (with-open-stream (stream (make-buffer-output-stream
                                 (buffer-end-point (make-buffer "*Messages2*"))))
        (fresh-line stream)
        (princ string stream))
      (show-message string :timeout nil))))

;; keys to find files
(define-command find-config () ()
  (find-file (concatenate 'string
                          (my-getenv "HOME")
                          "/.lem/init.lisp")))

(define-command my-find-definition () ()
  (lem-lisp-mode/internal::check-connection)
  (let ((symbol-name
           (lem-lisp-mode/internal::prompt-for-symbol-name "Describe symbol: "
                                                           (or (lem/buffer/internal::symbol-string-at-point (current-point)) ""))))
    (format t "looking up ~A~%" symbol-name)
    (lem-lisp-mode/internal::find-definitions-by-name symbol-name)))

;; set font
(lem-core/commands/font::font-size-set 13)

(define-command close-all-floating-windows () ()
  "close all floating windows in the current frame."
  (let ((frame (current-frame)))
    (when frame
      (dolist (window (frame-floating-windows frame))
        (delete-window window)))))

(setf *automatic-tab-completion* t)

(define-key *global-keymap* "C-x C-e" 'lem-lisp-mode/eval::lisp-eval-at-point)

(setf lem/directory-mode:*file-entry-inserters*
      (list #'lem/directory-mode/internal::insert-file-name))

;; lem already self-connects on a random micros port at startup, open a fixed one as well
(defparameter *eval-server-port* 4021)

(defun start-eval-server ()
  (handler-case
      (progn
        (micros:create-server :port *eval-server-port* :dont-close t :style :spawn)
        (message "eval server on port ~D" *eval-server-port*))
    (error (c)
      (message "eval server not started: ~A" c))))

(unless (equal (uiop:getenv "LEM_PHONE") "1")
  (add-hook *after-init-hook* 'start-eval-server))

;; lem cerrors when a command is redefined from a different location, which misfires on this config,
;; could have something to do with my nix flake or something
#+sbcl
(sb-ext:without-package-locks
  (defun lem-core::check-already-defined-command (name source-location)
    (flet ((source-file (location)
             (alexandria:when-let ((path (and location
                                              (sb-c:definition-source-location-namestring
                                                  location))))
               (pathname path))))
      (alexandria:when-let* ((command (lem-core::get-command name))
                             (old (source-file (lem-core::command-source-location command)))
                             (new (source-file source-location)))
        (unless (and (equal (pathname-name old) (pathname-name new))
                     (equal (pathname-type old) (pathname-type new)))
          (cerror "continue"
                  "~A is already defined in another file ~A"
                  name
                  (namestring old)))))))