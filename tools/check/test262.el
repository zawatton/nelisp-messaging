;;; test262.el --- run test262 files with nl-js -*- lexical-binding: t; -*-

;; Arguments: TEST262-DIRECTORY LIST-FILE RESULT-FILE.  One line per test is
;; appended to RESULT-FILE: "P path", "F path reason" or "S path feature".

;;; Code:

(require 'nl-js)

(defvar t262-dir nil)
(defvar t262-out nil)

(defconst t262-skip-features
  '("BigInt" "Proxy" "Reflect" "Reflect.construct" "Reflect.setPrototypeOf" "WeakRef" "FinalizationRegistry" "Temporal"
    "SharedArrayBuffer" "Atomics" "dynamic-import" "tail-call-optimization" "cross-realm" "ShadowRealm" "decorators"
    "explicit-resource-management" "import-attributes" "import-defer" "source-phase-imports" "iterator-helpers"
    "set-methods" "resizable-arraybuffer" "arraybuffer-transfer" "Float16Array" "uint8array-base64" "Array.fromAsync"
    "IsHTMLDDA" "iterator-sequencing" "Math.sumPrecise" "Atomics.pause" "Atomics.waitAsync" "upsert" "joint-iteration"
    "json-parse-with-source" "JSON.parse-with-source" "immutable-arraybuffer" "promise-try" "RegExp.escape"
    "regexp-duplicate-named-groups" "regexp-modifiers" "promise-with-resolvers" "array-grouping" "nonextensible-applies-to-private"
    "Error.isError" "Intl.DurationFormat" "canonical-tz"))

(defun t262-read (file)
  (with-temp-buffer
    (set-buffer-multibyte t)
    (let ((coding-system-for-read 'utf-8-unix))
      (insert-file-contents (expand-file-name file t262-dir)))
    (buffer-string)))

(defun t262-list (meta key)
  "Values of the list KEY in the front matter META."
  (cond ((string-match (concat "^" key ": *\\[\\([^]]*\\)\\]") meta)
         (split-string (match-string 1 meta) "[, \n]+" t))
        ((string-match (concat "^" key ":[ \t]*\n\\(\\(?:[ \t]+- .*\n\\)+\\)") meta)
         (mapcar (lambda (l) (string-trim (replace-regexp-in-string "\\`[ \t]+- " "" l)))
                 (split-string (match-string 1 meta) "\n" t)))))

(defvar t262-harness (make-hash-table :test 'equal))
(defun t262-include (name)
  (or (gethash name t262-harness)
      (puthash name (t262-read (concat "harness/" name)) t262-harness)))

(defun t262-note (kind file &optional why)
  (write-region (format "%s %s%s\n" kind file
                        (if why (concat " " (replace-regexp-in-string "[\n\r]" " " (truncate-string-to-width why 90))) ""))
                nil t262-out t 'silent))

(defun t262-run (file)
  (let* ((source (t262-read file))
         (meta (if (string-match "/\\*---\\(\\(.\\|\n\\)*?\\)---\\*/" source) (match-string 1 source) ""))
         (flags (t262-list meta "flags"))
         (features (t262-list meta "features"))
         (negative (and (string-match "^negative:" meta)
                        (string-match "type: *\\([A-Za-z0-9]+\\)" meta)
                        (match-string 1 meta)))
         (skip (or (seq-find (lambda (f) (member f t262-skip-features)) features)
                   (and (member "module" flags) "module")
                   (and (string-match-p "\\$262" source) "$262")
                   (and (string-match-p "\\beval(\\|\\bFunction(" source) "eval"))))
    (if skip (t262-note "S" file skip)
      (let* (printed
             (realm (nl-js-make-realm :time-limit 3 :max-depth 700
                                      :console (lambda (_ s) (push s printed))))
             (async (member "async" flags))
             failure)
        (condition-case err
            (progn
              (nl-js-define-function realm "print" (lambda (&rest a) (push (format "%s" (car a)) printed) :undefined))
              (unless (member "raw" flags)
                (dolist (inc (append '("sta.js" "assert.js") (and async '("doneprintHandle.js")) (t262-list meta "includes")))
                  (nl-js-run realm (t262-include inc))))
              (nl-js-run realm (if (member "onlyStrict" flags) (concat "\"use strict\";\n" source) source))
              (cond (negative (setq failure (concat "no error, wanted " negative)))
                    ((and async (not (member "Test262:AsyncTestComplete" printed)))
                     (setq failure (or (car printed) "async test did not finish")))))
          (nl-js-uncaught
           (unless (and negative (string-match-p (regexp-quote negative) (format "%s" (cadr err))))
             (setq failure (format "%s" (cadr err)))))
          (nl-js-limit (setq failure "limit"))
          (error (setq failure (format "lisp: %S" err))))
        (if failure (t262-note "F" file failure) (t262-note "P" file))))))

(let ((list (nth 1 command-line-args-left)))
  (setq t262-dir (nth 0 command-line-args-left)
        t262-out (nth 2 command-line-args-left))
  (setq command-line-args-left nil)
  (dolist (file (split-string (with-temp-buffer (insert-file-contents list) (buffer-string)) "\n" t))
    (t262-run file)))
;;; test262.el ends here
