;;; nl-maildir.el --- Maildir files and flags -*- lexical-binding: t; -*-

;; Copyright (C) 2026 nelisp-messaging contributors
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Pure file work on Maildir folders.  Names are made by other programs:
;; they are checked, symbolic links are refused, and a file may vanish at
;; any time.  A new or renamed message is never written over another one.

;;; Code:

(require 'cl-lib)

(define-error 'nl-maildir-error "Maildir error")
(define-error 'nl-maildir-bad-name "Unusable Maildir name" 'nl-maildir-error)
(define-error 'nl-maildir-link "Symbolic link or not a directory" 'nl-maildir-error)
(define-error 'nl-maildir-gone "Message is gone" 'nl-maildir-error)
(define-error 'nl-maildir-exists "Message name already taken" 'nl-maildir-error)

(defvar nl-maildir-info "-2,"
  "Text put between a file name and its flags when renaming.
\"-2,\" also works on Windows; the Maildir convention is \":2,\".")

(defconst nl-maildir--flags "DFPRST")
(defconst nl-maildir--info-regexp "\\(?:-2,\\|:2,\\)\\([A-Za-z]*\\)\\'")

(defvar nl-maildir--serial 0)

;;;; Names

(defun nl-maildir-plain-name-p (name)
  "Non-nil if NAME is one visible path component."
  (and (stringp name)
       (not (equal name ""))
       (not (eq (aref name 0) ?.))
       (not (string-match-p "[/\\]" name))
       (not (string-search (string 0) name))))

(defun nl-maildir--folder-name-p (name)
  (and (nl-maildir-plain-name-p name) (not (string-search ":" name))))

(defun nl-maildir-parse-name (file subdir)
  "Describe the message FILE of SUBDIR (\"new\" or \"cur\") as a plist."
  (let* ((case-fold-search nil)
         (at (string-match nl-maildir--info-regexp file))
         (flags (if at (match-string 1 file) ""))
         (base (if at (substring file 0 at) file))
         (uid (and (string-match "\\.U\\([0-9]+\\)\\." base) (match-string 1 base)))
         (validity (and (string-match "\\.V\\([0-9]+\\)\\." base) (match-string 1 base)))
         (epoch (and (string-match "\\`[0-9]+" file) (match-string 0 file))))
    (list :id (if (and uid validity) (concat uid "." validity) base)
          :file file
          :subdir subdir
          :flags flags
          :epoch (if (and epoch (<= (length epoch) 12)) (string-to-number epoch) 0)
          :uid (if uid (string-to-number uid) 0)
          :validity (if validity (string-to-number validity) 0)
          :seen (and (equal subdir "cur") (string-search "S" flags) t)
          :flagged (and (string-search "F" flags) t))))

(defun nl-maildir--newer-p (a b)
  "Order as messenger does: no UID first, else by UID, then download time."
  (let ((ua (plist-get a :uid)) (ub (plist-get b :uid)))
    (cond ((not (eq (> ua 0) (> ub 0))) (= ua 0))
          ((and (> ua 0) (/= (plist-get a :validity) (plist-get b :validity)))
           (> (plist-get a :validity) (plist-get b :validity)))
          ((and (> ua 0) (/= ua ub)) (> ua ub))
          ((/= (plist-get a :epoch) (plist-get b :epoch))
           (> (plist-get a :epoch) (plist-get b :epoch)))
          (t (string< (plist-get a :id) (plist-get b :id))))))

;;;; Directories

(defun nl-maildir--attributes (path)
  (condition-case nil (file-attributes path) (file-error nil)))

(defun nl-maildir--directory-p (path)
  "Non-nil if PATH is a directory and not a link to one."
  (eq (car (nl-maildir--attributes (directory-file-name path))) t))

(defun nl-maildir--file-p (path)
  "Non-nil if PATH is a regular file and not a link."
  (let ((a (nl-maildir--attributes path)))
    (and a (null (car a)) (eq (aref (nth 8 a) 0) ?-))))

(defun nl-maildir--subdir (folder sub)
  "Return the directory SUB of FOLDER, which must not be reached by a link."
  (let ((dir (expand-file-name sub folder)))
    (unless (and (nl-maildir--directory-p folder) (nl-maildir--directory-p dir))
      (signal 'nl-maildir-link (list dir)))
    dir))

(defun nl-maildir--names (dir)
  (condition-case nil
      (directory-files dir nil nil t)
    (file-error nil)))

(defun nl-maildir-folder (root &rest names)
  "Return the folder directory ROOT/NAMES..., refusing unusable names and links."
  (let ((path (directory-file-name (expand-file-name root))))
    (dolist (name names)
      (unless (nl-maildir--folder-name-p name)
        (signal 'nl-maildir-bad-name (list name)))
      (setq path (concat path "/" name))
      (unless (nl-maildir--directory-p path)
        (signal 'nl-maildir-link (list path))))
    path))

(defun nl-maildir-folders (root)
  "Return the sorted names of the subdirectories of ROOT that are Maildirs."
  (let ((out nil))
    (dolist (name (nl-maildir--names root))
      (let ((path (expand-file-name name root)))
        (when (and (nl-maildir--folder-name-p name)
                   (nl-maildir--directory-p path)
                   (or (nl-maildir--directory-p (expand-file-name "cur" path))
                       (nl-maildir--directory-p (expand-file-name "new" path))))
          (push name out))))
    (sort out #'string<)))

(defun nl-maildir-make (folder)
  "Create FOLDER with its tmp, new and cur directories."
  (dolist (sub '("tmp" "new" "cur"))
    (make-directory (expand-file-name sub folder) t))
  folder)

(defun nl-maildir-list (folder)
  "Return the messages of FOLDER, newest first.
new is read before cur, so a message moving between them is seen."
  (let ((entries (make-hash-table :test 'equal)))
    (dolist (sub '("new" "cur"))
      (let ((dir (expand-file-name sub folder)))
        (when (and (nl-maildir--directory-p folder) (nl-maildir--directory-p dir))
          (dolist (name (nl-maildir--names dir))
            (when (and (nl-maildir-plain-name-p name)
                       (nl-maildir--file-p (concat dir "/" name)))
              (let ((entry (nl-maildir-parse-name name sub)))
                (puthash (plist-get entry :id) entry entries)))))))
    (let (out)
      (maphash (lambda (_ v) (push v out)) entries)
      (sort out #'nl-maildir--newer-p))))

(defun nl-maildir-find (folder id)
  "Return the message of FOLDER with identity ID, or nil."
  (cl-find id (nl-maildir-list folder)
           :key (lambda (e) (plist-get e :id)) :test #'equal))

(defun nl-maildir-path (folder entry)
  "Return the file name of ENTRY in FOLDER, after checking its parts."
  (let ((file (plist-get entry :file))
        (sub (plist-get entry :subdir)))
    (unless (and (member sub '("new" "cur")) (nl-maildir-plain-name-p file))
      (signal 'nl-maildir-bad-name (list file)))
    (concat (nl-maildir--subdir folder sub) "/" file)))

(defun nl-maildir-read (folder entry &optional limit)
  "Return the bytes of ENTRY, at most LIMIT, or nil if the file is gone."
  (let ((path (nl-maildir-path folder entry)))
    (when (nl-maildir--attributes path)
      (unless (nl-maildir--file-p path)
        (signal 'nl-maildir-link (list path)))
      (condition-case nil
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally path nil 0 limit)
            (buffer-string))
        (file-missing nil)))))

;;;; Writing

(declare-function nelisp--syscall-path2 "ext:nelisp")

(defun nl-maildir--link (from to)
  "Make the hard link TO of FROM, failing if TO exists."
  (cond
   ((fboundp 'add-name-to-file) (add-name-to-file from to))
   ;; NeLisp: link(2) by number.  Loading its library that defines
   ;; `add-name-to-file' would replace `write-region' with one that needs
   ;; Mule functions the runtime does not have.
   ((and (fboundp 'nelisp--syscall-path2) (eq system-type 'gnu/linux)
         (string-prefix-p "x86_64" system-configuration))
    (let ((rc (nelisp--syscall-path2 86 from to)))
      (cond ((= rc -17) (signal 'file-already-exists (list to)))
            ((= rc -2) (signal 'file-missing (list from)))
            ((< rc 0) (signal 'file-error (list "Adding new name" rc to))))))
   (t (signal 'file-error (list "No hard link function" to)))))

(defun nl-maildir--move (from to)
  "Give the file FROM the name TO unless TO exists."
  (condition-case err
      (nl-maildir--link from to)
    (file-already-exists (signal 'nl-maildir-exists (list to)))
    (file-missing (signal 'nl-maildir-gone (list from)))
    (file-error
     ;; A file system without hard links: rename, which refuses an existing TO.
     (unless (nl-maildir--attributes from)
       (signal 'nl-maildir-gone (list from)))
     (condition-case nil
         (rename-file from to)
       (file-already-exists (signal 'nl-maildir-exists (list to)))
       (file-error (signal (car err) (cdr err))))))
  (when (nl-maildir--attributes from)
    (condition-case nil (delete-file from) (file-missing nil))))

(defun nl-maildir--flag-string (flags)
  "Return the letters of FLAGS sorted and without repeats."
  (apply #'string (sort (delete-dups (append flags nil)) #'<)))

(defun nl-maildir--check-flags (flags)
  (dolist (c (append flags nil))
    (unless (string-search (char-to-string c) nl-maildir--flags)
      (signal 'nl-maildir-bad-name (list flags)))))

(defun nl-maildir--set-once (folder entry add remove)
  (let* ((source (nl-maildir-path folder entry))
         (file (plist-get entry :file))
         (sub (plist-get entry :subdir))
         (case-fold-search nil)
         (at (string-match nl-maildir--info-regexp file))
         (old (if at (match-string 1 file) ""))
         (kept (cl-remove-if (lambda (c) (string-search (char-to-string c) remove))
                             (append old nil)))
         (new (nl-maildir--flag-string (append kept (append add nil)))))
    (if (and (equal new (nl-maildir--flag-string old))
             (not (and (equal sub "new") (string-search "S" add))))
        (progn (unless (nl-maildir--attributes source)
                 (signal 'nl-maildir-gone (list source)))
               entry)
      (let ((name (concat (if at (substring file 0 at) file) nl-maildir-info new)))
        (unless (nl-maildir--file-p source)
          (signal (if (nl-maildir--attributes source) 'nl-maildir-link 'nl-maildir-gone)
                  (list source)))
        (let ((target (concat (nl-maildir--subdir folder "cur") "/" name)))
          (unless (equal source target)
            (nl-maildir--move source target)))
        (nl-maildir-parse-name name "cur")))))

(cl-defun nl-maildir-set-flags (folder entry &key (add "") (remove ""))
  "Set the flags ADD and clear REMOVE (letters of DFPRST) on ENTRY.
The message moves to cur.  Return its new description.  If the file was
renamed meanwhile it is looked up once by identity."
  (nl-maildir--check-flags add)
  (nl-maildir--check-flags remove)
  (condition-case nil
      (nl-maildir--set-once folder entry add remove)
    (nl-maildir-gone
     (let ((again (nl-maildir-find folder (plist-get entry :id))))
       (unless again
         (signal 'nl-maildir-gone (list (plist-get entry :id))))
       (nl-maildir--set-once folder again add remove)))))

(defun nl-maildir-set-seen (folder entry seen)
  "Mark ENTRY read if SEEN, else unread."
  (if seen
      (nl-maildir-set-flags folder entry :add "S")
    (nl-maildir-set-flags folder entry :remove "S")))

(defun nl-maildir--unique ()
  "Return a file name no other delivery should make.  It names no host."
  (setq nl-maildir--serial (1+ nl-maildir--serial))
  (let ((now (float-time)))
    (format "%d.M%dP%dQ%dR%06x.nl" (floor now)
            (floor (* 1000000 (- now (floor now))))
            (emacs-pid) nl-maildir--serial (random #x1000000))))

(cl-defun nl-maildir-deliver (folder bytes &key (flags ""))
  "Store the unibyte string BYTES as a new message of FOLDER.
It is written in tmp and then given its final name in new, or in cur when
FLAGS is not empty.  Return its description."
  (when (multibyte-string-p bytes)
    (signal 'nl-maildir-error (list "message must be a unibyte string")))
  (nl-maildir--check-flags flags)
  (let ((tmp (nl-maildir--subdir folder "tmp"))
        (sub (if (equal flags "") "new" "cur"))
        (tries 0)
        (done nil))
    (let ((dir (nl-maildir--subdir folder sub)))
      (while (not done)
        (let* ((unique (nl-maildir--unique))
               (name (if (equal flags "")
                         unique
                       (concat unique nl-maildir-info (nl-maildir--flag-string flags))))
               (source (concat tmp "/" unique))
               (made nil))
          (condition-case err
              (unwind-protect
                  (progn
                    (let ((coding-system-for-write 'binary))
                      (write-region bytes nil source nil 'silent nil 'excl))
                    (setq made t)
                    (nl-maildir--move source (concat dir "/" name))
                    (setq done (nl-maildir-parse-name name sub)))
                (when (and made (not done))
                  (condition-case nil (delete-file source) (file-error nil))))
            ((file-already-exists nl-maildir-exists)
             (setq tries (1+ tries))
             (when (> tries 5)
               (signal (car err) (cdr err))))))))
    done))

(provide 'nl-maildir)
;;; nl-maildir.el ends here
