;;; Copyright (c) 2026 uim Project https://github.com/uim/uim
;;;
;;; All rights reserved.
;;;
;;; Redistribution and use in source and binary forms, with or without
;;; modification, are permitted provided that the following conditions
;;; are met:
;;; 1. Redistributions of source code must retain the above copyright
;;;    notice, this list of conditions and the following disclaimer.
;;; 2. Redistributions in binary form must reproduce the above copyright
;;;    notice, this list of conditions and the following disclaimer in the
;;;    documentation and/or other materials provided with the distribution.
;;; 3. Neither the name of authors nor the names of its contributors
;;;    may be used to endorse or promote products derived from this software
;;;    without specific prior written permission.
;;;
;;; THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS ``AS IS'' AND
;;; ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
;;; IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
;;; ARE DISCLAIMED.  IN NO EVENT SHALL THE COPYRIGHT HOLDERS OR CONTRIBUTORS BE LIABLE
;;; FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
;;; DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
;;; OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
;;; HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
;;; LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY
;;; OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF
;;; SUCH DAMAGE.
;;;;

(require-extension (unittest))

;; The deprecated names with the "-utf8" suffix are defined without
;; japanese-utf8.scm and so on because ~/.uim may use them.
(require "japanese.scm")
(require "japanese-kana.scm")
(require "japanese-azik.scm")
(require "japanese-kzik.scm")
(require "japanese-act.scm")

(test-begin "deprecated -utf8 names")
(test-eq ja-rk-rule ja-rk-rule-utf8)
(test-eq ja-wide ja-wide-utf8)
(test-eq ja-kana-hiragana-rule ja-kana-hiragana-rule-utf8)
(test-eq ja-azik-rule ja-azik-rule-utf8)
(test-eq ja-kzik-rule ja-kzik-rule-utf8)
(test-eq ja-act-rule ja-act-rule-utf8)
(test-end)

(test-begin "ja-rk-rule-update-utf8")
(let ((rule '((("q")) ("きゅー" "キュー" "ｷｭｰ"))))
  (set! ja-rk-rule-basic (cons rule ja-rk-rule-basic))
  (ja-rk-rule-update-utf8)
  (test-equal rule (car ja-rk-rule))
  (test-eq ja-rk-rule ja-rk-rule-utf8)
  (test-eq ja-rk-rule-basic ja-rk-rule-basic-utf8))
(test-end)

(test-begin "ja-kana-string")
(test-equal "た" (ja-kana-string (char->integer #\q) 'jp-keyboard))
(test-equal "た" (ja-kana-string (char->integer #\Q) 'jp-keyboard))
(test-equal "ぁ" (ja-kana-string (char->integer #\#) 'jp-keyboard))
(test-equal "ゃ" (ja-kana-string (char->integer #\') 'jp-keyboard))
(test-equal "ろ" (ja-kana-string (char->integer #\\) 'jp-keyboard))
(test-equal "け" (ja-kana-string (char->integer #\') 'us-keyboard))
(test-equal "む" (ja-kana-string (char->integer #\\) 'us-keyboard))
(test-false (ja-kana-string (char->integer #\space) 'jp-keyboard))
(test-false (ja-kana-string 12354 'jp-keyboard))
(test-end)

(test-report-result)
