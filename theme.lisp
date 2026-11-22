(in-package :lemetnal)

(lem:define-color-theme "metnal-warm" ("lem-default")
  (:display-background-mode :dark)

  ;; warm amber/brown colors
  (:base00 "#1a1410") ;; background (deep warm black)
  (:base01 "#2a2118") ;; lighter background
  (:base02 "#3d3128") ;; selection background
  (:base03 "#7a6652") ;; comments, muted
  (:base04 "#9c8b78") ;; dark foreground
  (:base05 "#d5c4a1") ;; default foreground
  (:base06 "#e8d5b5") ;; light foreground
  (:base07 "#f5e6cc") ;; lightest foreground
  (:base08 "#d4845e") ;; red/terracotta - variables, errors
  (:base09 "#c9956b") ;; orange/amber - constants, timestamps
  (:base0a "#e8a87c") ;; yellow/peach - types, titles
  (:base0b "#a6b562") ;; green (muted olive) - strings
  (:base0c "#8aab8e") ;; cyan (sage) - builtins
  (:base0d "#b5824a") ;; blue (bronze) - functions
  (:base0e "#c4956a") ;; purple (warm tan) - keywords
  (:base0f "#8b6b4a") ;; brown - special

  ;; some core colors
  (:foreground "#d5c4a1")
  (:background "#1a1410")
  (:inactive-window-background "#151110")
  (lem-core:region :foreground nil :background "#3d3128")
  (lem-core:cursor :foreground "#1a1410" :background "#e8a87c")
  (lem-core:modeline :foreground "#d5c4a1" :background "#2a2118")
  (lem-core:modeline-inactive :foreground "#7a6652" :background "#1e1812")

  ;; syntax highlighting
  (lem-core:syntax-warning-attribute :foreground "#d4845e")
  (lem/buffer/internal:syntax-string-attribute :foreground "#a6b562")
  (lem/buffer/internal:syntax-comment-attribute :foreground "#7a6652")
  (lem/buffer/internal:syntax-keyword-attribute :foreground "#c4956a")
  (lem/buffer/internal:syntax-constant-attribute :foreground "#c9956b")
  (lem/buffer/internal:syntax-function-name-attribute :foreground "#b5824a")
  (lem/buffer/internal:syntax-variable-attribute :foreground "#d4845e")
  (lem/buffer/internal:syntax-type-attribute :foreground "#e8a87c")
  (lem-core:syntax-builtin-attribute :foreground "#8aab8e")

  ;; whitespace / control-char markers (tabs, zero-width dots)
  (lem-core::special-char-attribute :foreground "#7a6652")

  ;; document/markup
  (document-header1-attribute :foreground "#f5e6cc" :bold t)
  (document-header2-attribute :foreground "#e8a87c" :bold t)
  (document-header3-attribute :foreground "#c9956b" :bold t)
  (document-header4-attribute :foreground "#b5824a" :bold t)
  (document-header5-attribute :foreground "#a6b562" :bold t)
  (document-header6-attribute :foreground "#8aab8e" :bold t)
  (document-bold-attribute :bold t)
  (document-italic-attribute :foreground "#c9956b")
  (document-underline-attribute :underline t)
  (document-link-attribute :foreground "#b5824a" :underline t)
  (document-list-attribute :foreground "#c9956b")
  (document-code-block-attribute :background "#2a2118" :foreground "#d5c4a1")
  (document-inline-code-attribute :background "#2a2118" :foreground "#d4845e")
  (document-blockquote-attribute :foreground "#9c8b78")
  (document-table-attribute :foreground "#d5c4a1" :background "#2a2118")
  (document-task-list-attribute :foreground "#a6b562")
  (document-metadata-attribute :foreground "#b5824a")

  ;; organ-mode highlighting
  (organ/organ-mode::organ-header-stars-attribute
   :foreground "#8b7355")
  (organ/organ-mode::organ-header-title-attribute
   :foreground "#e8a87c" :bold t)
  (organ/organ-mode::organ-header-todo-attribute
   :foreground "#d4845e")
  (organ/organ-mode::organ-timestamp-attribute
   :foreground "#c9956b")
  (organ/organ-mode::organ-block-attribute
   :foreground "#7a6652")
  (organ/organ-mode::organ-list-bullet-attribute
   :foreground "#c9956b")
  (organ/organ-mode::organ-table-delimiter-attribute
   :foreground "#7a6652")
  (organ/organ-mode::organ-keyword-attribute
   :foreground "#7a6652")
  (organ/organ-mode::organ-latex-env-attribute
   :foreground "#b5824a")
  (organ/organ-mode::organ-block-keyword-attribute
   :foreground "#d4845e")

  ;; completion popup
  (lem/popup-menu::popup-menu-attribute :foreground "#f5e6cc" :background "#5a4030")

  ;; agenda-mode highlighting
  (organ/agenda-mode::agenda-keyword-attribute
   :foreground "#d4845e")
  (organ/agenda-mode::agenda-time-attribute
   :foreground "#c9956b")
  (organ/agenda-mode::agenda-state-attribute
   :foreground "#b5824a")
  (organ/agenda-mode::agenda-day-attribute
   :foreground "#e8a87c" :bold t))

;; nil keeps metnal-warm instead of following the wallpaper
(defvar *wallpaper-theme* t)

;; written by the quickshell theming scripts
(defun wallpaper-colors-file ()
  (merge-pathnames
   "theme/colors.json"
   (uiop:ensure-directory-pathname
    (or (uiop:getenvp "XDG_STATE_HOME")
        (merge-pathnames ".local/state/" (user-homedir-pathname))))))

(defun read-wallpaper-colors ()
  (let ((file (wallpaper-colors-file)))
    (when (probe-file file)
      (ignore-errors (yason:parse file)))))

(defun blend (a b amount)
  (let ((a (lem/common/color:parse-color a))
        (b (lem/common/color:parse-color b)))
    (flet ((mix (x y)
             (round (+ x (* (- y x) amount)))))
      (format nil
              "#~2,'0x~2,'0x~2,'0x"
              (mix (lem/common/color:color-red a) (lem/common/color:color-red b))
              (mix (lem/common/color:color-green a) (lem/common/color:color-green b))
              (mix (lem/common/color:color-blue a) (lem/common/color:color-blue b))))))

;; anything the palette doesnt cover keeps its metnal-warm color
(defun define-wallpaper-theme (colors)
  (if (null colors)
      (lem:define-color-theme "wallpaper" ("metnal-warm"))
      (flet ((c (role)
               (gethash role colors)))
        (let ((comment (blend (c "dim") (c "bg") 0.35)))
          (lem:define-color-theme "wallpaper" ("metnal-warm")
            (:display-background-mode (if (equal (c "mode") "light")
                                          :light
                                          :dark))
            (:base00 (c "bg"))
            (:base01 (c "bg1"))
            (:base02 (c "bg2"))
            (:base03 comment)
            (:base04 (c "dim"))
            (:base05 (c "fg"))
            (:base06 (c "fg"))
            (:base07 (c "fg"))
            (:base08 (c "error"))
            (:base09 (c "warning"))
            (:base0a (c "secondary"))
            (:base0b (c "success"))
            (:base0c (c "info"))
            (:base0d (c "accent"))
            (:base0e (c "tertiary"))
            (:base0f (c "dim"))

            (:foreground (c "fg"))
            (:background (c "bg"))
            (:inactive-window-background (c "bg"))
            (lem-core:region :foreground nil :background (c "bg2"))
            (lem-core:cursor :foreground (c "accentFg") :background (c "accent"))
            (lem-core:modeline :foreground (c "fg") :background (c "bg1"))
            (lem-core:modeline-inactive :foreground (c "dim") :background (c "bg"))

            (lem-core:syntax-warning-attribute :foreground (c "error"))
            (lem/buffer/internal:syntax-string-attribute :foreground (c "success"))
            (lem/buffer/internal:syntax-comment-attribute :foreground comment)
            (lem/buffer/internal:syntax-keyword-attribute :foreground (c "tertiary"))
            (lem/buffer/internal:syntax-constant-attribute :foreground (c "warning"))
            (lem/buffer/internal:syntax-function-name-attribute :foreground (c "accent"))
            (lem/buffer/internal:syntax-variable-attribute :foreground (c "fg"))
            (lem/buffer/internal:syntax-type-attribute :foreground (c "secondary"))
            (lem-core:syntax-builtin-attribute :foreground (c "info"))

            ;; whitespace / control-char markers (tabs, zero-width dots) — keep dim
            (lem-core::special-char-attribute :foreground comment)

            (document-header1-attribute :foreground (c "accent") :bold t)
            (document-header2-attribute :foreground (c "secondary") :bold t)
            (document-header3-attribute :foreground (c "tertiary") :bold t)
            (document-header4-attribute :foreground (c "info") :bold t)
            (document-header5-attribute :foreground (c "success") :bold t)
            (document-header6-attribute :foreground (c "warning") :bold t)
            (document-italic-attribute :foreground (c "tertiary"))
            (document-link-attribute :foreground (c "accent") :underline t)
            (document-list-attribute :foreground (c "warning"))
            (document-code-block-attribute :background (c "bg1") :foreground (c "fg"))
            (document-inline-code-attribute :background (c "bg1") :foreground (c "tertiary"))
            (document-blockquote-attribute :foreground (c "dim"))
            (document-table-attribute :foreground (c "fg") :background (c "bg1"))
            (document-task-list-attribute :foreground (c "success"))
            (document-metadata-attribute :foreground (c "secondary"))

            (organ/organ-mode::organ-header-stars-attribute :foreground comment)
            (organ/organ-mode::organ-header-title-attribute :foreground (c "accent") :bold t)
            (organ/organ-mode::organ-header-todo-attribute :foreground (c "error"))
            (organ/organ-mode::organ-timestamp-attribute :foreground (c "warning"))
            (organ/organ-mode::organ-block-attribute :foreground comment)
            (organ/organ-mode::organ-list-bullet-attribute :foreground (c "warning"))
            (organ/organ-mode::organ-table-delimiter-attribute :foreground comment)
            (organ/organ-mode::organ-keyword-attribute :foreground comment)
            (organ/organ-mode::organ-latex-env-attribute :foreground (c "secondary"))
            (organ/organ-mode::organ-block-keyword-attribute :foreground (c "tertiary"))

            (lem/popup-menu::popup-menu-attribute :foreground (c "fg") :background (c "bg2"))

            (organ/agenda-mode::agenda-keyword-attribute :foreground (c "error"))
            (organ/agenda-mode::agenda-time-attribute :foreground (c "warning"))
            (organ/agenda-mode::agenda-state-attribute :foreground (c "secondary"))
            (organ/agenda-mode::agenda-day-attribute :foreground (c "accent") :bold t))))))

;; lem's base-color reads only a theme's own specs, never its parent's
(defun inherit-theme-colors (name)
  (let* ((theme (lem-core::find-color-theme name))
         (parent (lem-core::find-color-theme (lem-core::color-theme-parent theme)))
         (own (remove-if (lambda (spec) (and (keywordp (car spec)) (null (second spec))))
                         (lem-core::color-theme-specs theme))))
    (setf (lem-core::color-theme-specs theme)
          (append own
                  (remove-if (lambda (spec) (or (not (keywordp (car spec))) (assoc (car spec) own)))
                             (lem-core::color-theme-specs parent))))))

(defvar *wallpaper-colors-date*
  :uninitialized
  "Last seen write-date of colors.json. starts as a sentinel (not nil) so the first
refresh-wallpaper-theme always defines the wallpaper theme, even when colors.json is
missing (nil).")

;; repaints once the file changes, but only while the wallpaper theme is the one in use
(defun refresh-wallpaper-theme ()
  (let ((date (ignore-errors (file-write-date (wallpaper-colors-file)))))
    (unless (eql date *wallpaper-colors-date*)
      (setf *wallpaper-colors-date* date)
      (define-wallpaper-theme (read-wallpaper-colors))
      (inherit-theme-colors "wallpaper")
      (when (equal (lem:current-theme) "wallpaper")
        (lem:load-theme "wallpaper" nil)))))

(defvar *wallpaper-timer* nil)

(if *wallpaper-theme*
    (progn
      (refresh-wallpaper-theme)
      (lem:load-theme "wallpaper")
      (unless *wallpaper-timer*
        (setf *wallpaper-timer*
              (lem:start-timer (lem:make-timer 'refresh-wallpaper-theme :name "wallpaper-theme")
                               2000
                               :repeat t))))
    (lem:load-theme "metnal-warm"))