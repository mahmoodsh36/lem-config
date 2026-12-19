(in-package :lemetnal)

;; organ config
(setf organ:*organ-files*
      `((:path (,(cltpt/file-utils:as-dir-path
                  (cltpt/file-utils:join-paths
                   *brain-dir*
                   "notes")))
         :glob "*.org"
         :format "org-mode")))

(setf organ/capture:*organ-capture-templates*
      `((:key #\d
         :name "default"
         :dir ,*daily-dir*
         :if-new "%(lemetnal::daily-file-header (get-universal-time))"
         :entry "
* TODO %organ/capture::cursor"
         :filename "%(lemetnal::daily-date-string (get-universal-time)).org")
        (:key #\n
         :name "new note"
         :dir ,*notes-dir*
         :if-new "#+title:
#+date: %(organ/utils:format-timestamp)
#+filetags: :note:
#+identifier: %(organ/capture:unique-timestamp \"notes/\")"
         :filename "%(organ/capture:unique-timestamp \"notes/\").org")
        (:key #\t
         :name "agenda todo"
         :dir ,*notes-dir*
         :if-new "#+title: agenda
#+date: %(organ/utils:format-timestamp)
#+filetags: :todo:"
         :entry "
* TODO %organ/capture::cursor"
         :filename "%(lemetnal::organ-agenda-filename)")))

(defun organ-file-for-id (id)
  (let ((node (cltpt/roam:get-node-by-id (organ:current-roamer) id)))
    (when node
      (cltpt/roam:node-file node))))

(defun organ-agenda-filename ()
  (let ((filepath (organ-file-for-id "1707341551")))
    (if filepath
        (cltpt/file-utils:file-basename filepath)
        "agenda.org")))

(add-hook *after-init-hook*
          (lambda () (organ/roam::start-roam-rescan)))

;; only show first instance of a repeated task
(setf organ:*agenda-first-repeat-only* t)

(setf organ:*roam-titles-include-id* t)

;; customize agenda states
(setf cltpt/agenda::*agenda-seqs*
      (list
       (cltpt/agenda::make-state-sequence-desc
        :name 'basic
        :state-descs (list
                      (cltpt/agenda::make-state-desc
                       :name 'todo
                       :is-terminal nil)
                      (cltpt/agenda::make-state-desc
                       :name 'go
                       :is-terminal nil)
                      (cltpt/agenda::make-state-desc
                       :name 'done
                       :is-terminal t)
                      (cltpt/agenda::make-state-desc
                       :name 'canceled
                       :is-terminal t)
                      (cltpt/agenda::make-state-desc
                       :name 'cancelled
                       :is-terminal t)))))

(led-key
 "E"
 (cmd
  (find-file
   (format nil
           "~A/cltpt/tests/test.org"
           (my-getenv "WORK_DIR")))))

(lem:define-command books-find () ()
  (if organ:*organ-files*
      (let* ((rmr (cltpt/roam:roamer-from-files organ:*organ-files*))
             (book-nodes
               (remove-if-not
                (lambda (node)
                  (let ((text-obj (cltpt/roam:node-text-obj node)))
                    (and text-obj
                         (cltpt/base:alist-get
                          (cltpt/base:text-object-property text-obj :keywords-alist)
                          "book_title"))))
                (cltpt/roam:roamer-nodes rmr)))
             (items
               (loop for node in book-nodes
                     for text-obj = (cltpt/roam:node-text-obj node)
                     for kw-alist = (cltpt/base:text-object-property text-obj :keywords-alist)
                     for book-title = (cltpt/base:alist-get kw-alist "book_title")
                     for book-author = (cltpt/base:alist-get kw-alist "book_author")
                     for book-year = (cltpt/base:alist-get kw-alist "book_year")
                     collect (lem/completion-mode:make-completion-item
                              :label book-title
                              :detail (format nil
                                              "~{~A~^  ~}"
                                              (remove nil
                                                      (list book-author
                                                            book-year
                                                            (file-namestring
                                                             (cltpt/roam:node-file node)))))))))
        (if items
            (let* ((choice-str
                     (lem:prompt-for-string
                      "books-find: "
                      :completion-function (lambda (x)
                                             (lem:completion-strings
                                              x
                                              items
                                              :key #'lem/completion-mode:completion-item-label))))
                   (choice-idx (position choice-str
                                         items
                                         :key #'lem/completion-mode:completion-item-label
                                         :test #'string=))
                   (choice (elt book-nodes choice-idx)))
              (let ((buffer (lem:find-file-buffer (cltpt/roam:node-file choice))))
                (lem:switch-to-buffer buffer)))
            (lem:message "no books found.")))
      (lem:message "you must customize *organ-files* first.")))

(led-key
 "r"
 organ:*organ-keymap*)
(led-key "r b" 'books-find)
(led-key "r h" 'organ/organ-mode:organ-open-attach-dir)
(led-key "r o" 'organ/organ-mode::organ-open-at-point)

(defun organ-open-node-by-id (id)
  "open the file of the roam node with ID and jump to its element."
  (let ((node (cltpt/roam:get-node-by-id (organ:current-roamer) id)))
    (if node
        (organ::open-roam-node node)
        (lem:message "no node with id ~A" id))))

(led-key "f m" (cmd (organ-open-node-by-id "tbl-albums")))

(defconstant seconds-per-day (* 24 60 60))

(defun daily-date-string (universal-time)
  (multiple-value-bind (sec minute hour day month year) (decode-universal-time universal-time)
    (format nil "~4,'0D-~2,'0D-~2,'0D" year month day)))

(defun daily-current-buffer-universal-time ()
  (let ((base (ignore-errors (pathname-name (lem:buffer-filename (lem:current-buffer))))))
    (or (ignore-errors
          (when (and (stringp base)
                     (>= (length base) 10)
                     (char= (char base 4) #\-)
                     (char= (char base 7) #\-))
            (encode-universal-time
             0
             0
             12
             (parse-integer base :start 8 :end 10)
             (parse-integer base :start 5 :end 7)
             (parse-integer base :start 0 :end 4))))
        (get-universal-time))))

(defun daily-file-header (universal-time)
  (format nil "#+filetags: :daily:~%#+title: ~A" (daily-date-string universal-time)))

(defun open-daily-file (universal-time)
  (let* ((date-string (daily-date-string universal-time))
         (buffer (lem:find-file-buffer
                  (cltpt/file-utils:join-paths *daily-dir* (format nil "~A.org" date-string)))))
    (lem:switch-to-buffer buffer)
    (when (string= (lem:buffer-text buffer) "")
      (lem:insert-string (lem:current-point) (daily-file-header universal-time)))))

(lem:define-command open-todays-file () ()
  "open todays daily file."
  (open-daily-file (get-universal-time)))

(lem:define-command open-prev-daily-file () ()
  "open the daily file for the day before the current file's day."
  (open-daily-file (- (daily-current-buffer-universal-time) seconds-per-day)))

(lem:define-command open-next-daily-file () ()
  "open the daily file for the day after the current file's day."
  (open-daily-file (+ (daily-current-buffer-universal-time) seconds-per-day)))

;; daily file keys
(led-key "a o" 'open-todays-file)
(led-key "a <" 'open-prev-daily-file)
(led-key "a >" 'open-next-daily-file)

(led-key "a i" 'organ/organ-mode::organ-insert-timestamp)
(led-key "a s" 'organ/organ-mode::organ-schedule)
(led-key "a d" 'organ/organ-mode::organ-deadline)

(setf organ/organ-mode:*organ-latex-preview-auto* t)

(setf cltpt/latex-previews:*latex-preview-preamble*
      (concatenate
       'string
       cltpt/latex-previews:*latex-preview-preamble*
       "\\usepackage{\\string~/.lem/common}\\usepackage{\\string~/.lem/private}"))

;; prevent transient popup for organ-mode
(defmethod lem/transient:mode-transient-keymap ((mode organ/organ-mode::organ-mode))
  nil)