;;; test-uim-leim.el --- Tests of uim.el through LEIM  -*- lexical-binding: t; indent-tabs-mode: nil -*-
;;
;;  Copyright (c) 2026-2027 uim Project https://github.com/uim/uim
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
;;

;;; Commentary:

;; Uses uim through LEIM, the input methods that set-input-method and
;; C-\ choose from.

;;; Code:

(ert-deftest uim-test-leim ()
  (ert-with-test-buffer-selected ()
    (set-input-method "japanese-skk-uim")
    (execute-kbd-macro (kbd "C-j k a"))
    (should (equal uim-test-ka (buffer-string)))
    (deactivate-input-method)
    (should-not uim-mode)))

;; C-\ doesn't turn on an input method in a read-only buffer.
(ert-deftest uim-test-leim-read-only ()
  (ert-with-test-buffer-selected ()
    (setq buffer-read-only t)
    (let ((default-input-method "japanese-skk-uim"))
      (toggle-input-method))
    (should-not current-input-method)
    (should-not uim-mode)))

;;; test-uim-leim.el ends here
