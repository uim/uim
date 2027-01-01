;;; indent.el --- Check indentation  -*- lexical-binding: t; indent-tabs-mode: nil -*-
;;
;;  Copyright (c) 2027 uim Project https://github.com/uim/uim
;;
;;  All rights reserved.
;;
;;  Redistribution and use in source and binary forms, with or
;;  without modification, are permitted provided that the
;;  following conditions are met:
;;
;;  1. Redistributions of source code must retain the above
;;     copyright notice, this list of conditions and the
;;     following disclaimer.
;;  2. Redistributions in binary form must reproduce the above
;;     copyright notice, this list of conditions and the
;;     following disclaimer in the documentation and/or other
;;     materials provided with the distribution.
;;  3. Neither the name of authors nor the names of its
;;     contributors may be used to endorse or promote products
;;     derived from this software without specific prior written
;;     permission.
;;
;;  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND
;;  CONTRIBUTORS "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES,
;;  INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES OF
;;  MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
;;  DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR
;;  CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
;;  SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
;;  NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
;;  LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
;;  HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
;;  CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR
;;  OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
;;  SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

;;; Commentary:

;; Fails when the files given after this file aren't indented as Emacs
;; indents them: it deletes the trailing whitespace, indents all the
;; lines and uses tabs for the indentation only when indent-tabs-mode
;; is non-nil.

;;; Code:

;; For the indentation of the macros of ERT in the tests.
(require 'ert-x)
;; For binding tabify-regexp dynamically.
(require 'tabify)

(defun uim-test-indent-file (file)
  "Return the line numbers of FILE that Emacs would indent differently."
  (with-current-buffer (find-file-noselect file)
    (let ((original (split-string (buffer-string) "\n"))
          (inhibit-message t)
          (line 1)
          lines)
      (delete-trailing-whitespace)
      (indent-region (point-min) (point-max))
      ;; indent-region keeps the indentation that has the same width.
      (if indent-tabs-mode
          (let ((tabify-regexp "^\t* [ \t]+"))
            (tabify (point-min) (point-max)))
        (goto-char (point-min))
        (while (re-search-forward "^ *\t[ \t]*" nil t)
          (untabify (match-beginning 0) (match-end 0))))
      (dolist (indented (split-string (buffer-string) "\n"))
        (unless (equal indented (car original))
          (push line lines))
        (setq original (cdr original))
        (setq line (1+ line)))
      ;; The blank lines at the end are deleted.
      (when original
        (push line lines))
      (nreverse lines))))

(let ((failed nil))
  (dolist (file command-line-args-left)
    (dolist (line (uim-test-indent-file file))
      (setq failed t)
      (message "%s:%d: Not indented as Emacs does" file line)))
  (setq command-line-args-left nil)
  (kill-emacs (if failed 1 0)))

;;; indent.el ends here
