;;; wineime-custom.scm: Customization variables for wineime.scm
;;;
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

(require "i18n.scm")

(define wineime-im-name-label (N_ "wineime"))
(define wineime-im-short-desc (N_ "Windows IME such as ATOK through Wine"))

(define-custom-group 'wineime
                     wineime-im-name-label
                     wineime-im-short-desc)

;;
;; toolbar
;;

(define wineime-input-mode-indication-alist
  (list
   (list 'action_wineime_direct
         'ja_direct
         "-"
         (N_ "Direct input")
         (N_ "Direct input mode"))
   (list 'action_wineime_hiragana
         'ja_hiragana
         "あ"
         (N_ "Hiragana")
         (N_ "Hiragana input mode"))
   (list 'action_wineime_katakana
         'ja_katakana
         "ア"
         (N_ "Katakana")
         (N_ "Katakana input mode"))
   (list 'action_wineime_halfkana
         'ja_halfkana
         "ｱ"
         (N_ "Halfwidth Katakana")
         (N_ "Halfwidth Katakana input mode"))
   (list 'action_wineime_halfwidth_alnum
         'ja_halfwidth_alnum
         "a"
         (N_ "Halfwidth Alphanumeric")
         (N_ "Halfwidth Alphanumeric input mode"))
   (list 'action_wineime_fullwidth_alnum
         'ja_fullwidth_alnum
         "Ａ"
         (N_ "Fullwidth Alphanumeric")
         (N_ "Fullwidth Alphanumeric input mode"))))

(define wineime-kana-input-method-indication-alist
  (list
   (list 'action_wineime_roma
         'ja_romaji
         "Ｒ"
         (N_ "Romaji")
         (N_ "Romaji input mode"))
   (list 'action_wineime_kana
         'ja_kana
         "か"
         (N_ "Kana")
         (N_ "Kana input mode"))))

;;; Buttons

(define-custom 'wineime-widgets '(widget_wineime_input_mode
                                  widget_wineime_kana_input_method)
  '(wineime toolbar)
  (list 'ordered-list
        (list 'widget_wineime_input_mode
              (N_ "Input mode")
              (N_ "Input mode"))
        (list 'widget_wineime_kana_input_method
              (N_ "Kana input method")
              (N_ "Kana input method")))
  (N_ "Enabled toolbar buttons")
  (N_ "long description will be here."))

;; wineime-configure-widgets is not defined at this point. So wrapping
;; into lambda.
(custom-add-hook 'wineime-widgets
                 'custom-set-hooks
                 (lambda ()
                   (wineime-configure-widgets)))

;;; Input mode

;; The input method starts the bridge when it is turned on, so the
;; direct input mode keeps Wine from starting with every application.
(define-custom 'default-widget_wineime_input_mode 'action_wineime_direct
  '(wineime toolbar)
  (cons 'choice
        (map indication-alist-entry-extract-choice
             wineime-input-mode-indication-alist))
  (N_ "Default input mode")
  (N_ "long description will be here."))

(define-custom 'wineime-input-mode-actions
               (map car wineime-input-mode-indication-alist)
  '(wineime toolbar)
  (cons 'ordered-list
        (map indication-alist-entry-extract-choice
             wineime-input-mode-indication-alist))
  (N_ "Input mode menu items")
  (N_ "long description will be here."))

;; value dependency
(if custom-full-featured?
    (custom-add-hook 'wineime-input-mode-actions
                     'custom-set-hooks
                     (lambda ()
                       (custom-choice-range-reflect-olist-val
                        'default-widget_wineime_input_mode
                        'wineime-input-mode-actions
                        wineime-input-mode-indication-alist))))

;; activity dependency
(custom-add-hook 'default-widget_wineime_input_mode
                 'custom-activity-hooks
                 (lambda ()
                   (memq 'widget_wineime_input_mode wineime-widgets)))

(custom-add-hook 'wineime-input-mode-actions
                 'custom-activity-hooks
                 (lambda ()
                   (memq 'widget_wineime_input_mode wineime-widgets)))

;; dynamic reconfiguration
(custom-add-hook 'default-widget_wineime_input_mode
                 'custom-set-hooks
                 (lambda ()
                   (wineime-configure-widgets)))

(custom-add-hook 'wineime-input-mode-actions
                 'custom-set-hooks
                 (lambda ()
                   (wineime-configure-widgets)))

;;; Kana input method

(define-custom 'default-widget_wineime_kana_input_method 'action_wineime_roma
  '(wineime toolbar)
  (cons 'choice
        (map indication-alist-entry-extract-choice
             wineime-kana-input-method-indication-alist))
  (N_ "Default kana input method")
  (N_ "long description will be here."))

(define-custom 'wineime-kana-input-method-actions
               (map car wineime-kana-input-method-indication-alist)
  '(wineime toolbar)
  (cons 'ordered-list
        (map indication-alist-entry-extract-choice
             wineime-kana-input-method-indication-alist))
  (N_ "Kana input method menu items")
  (N_ "long description will be here."))

;; value dependency
(if custom-full-featured?
    (custom-add-hook 'wineime-kana-input-method-actions
                     'custom-set-hooks
                     (lambda ()
                       (custom-choice-range-reflect-olist-val
                        'default-widget_wineime_kana_input_method
                        'wineime-kana-input-method-actions
                        wineime-kana-input-method-indication-alist))))

;; activity dependency
(custom-add-hook 'default-widget_wineime_kana_input_method
                 'custom-activity-hooks
                 (lambda ()
                   (memq 'widget_wineime_kana_input_method wineime-widgets)))

(custom-add-hook 'wineime-kana-input-method-actions
                 'custom-activity-hooks
                 (lambda ()
                   (memq 'widget_wineime_kana_input_method wineime-widgets)))

;; dynamic reconfiguration
(custom-add-hook 'default-widget_wineime_kana_input_method
                 'custom-set-hooks
                 (lambda ()
                   (wineime-configure-widgets)))

(custom-add-hook 'wineime-kana-input-method-actions
                 'custom-set-hooks
                 (lambda ()
                   (wineime-configure-widgets)))

;;
;; behavior
;;

(define-custom 'wineime-keyboard-type-for-kana-input-method 'jp-keyboard
  '(wineime)
  (list 'choice
        (list 'jp-keyboard
              (N_ "Japanese keyboard")
              (N_ "long description will be here."))
        (list 'us-keyboard
              (N_ "US keyboard")
              (N_ "long description will be here.")))
  (N_ "Keyboard type for kana input method")
  (N_ "long description will be here."))

;;
;; bridge process
;;

(define-custom-group 'wineime-bridge
                     (N_ "wineime bridge")
                     (N_ "Settings of wineime-bridge.exe and Wine"))

(define-custom 'wineime-wine-command "wine"
  '(wineime-bridge)
  '(string ".*")
  (N_ "Wine command")
  (N_ "Command name or path of wine"))

(define-custom 'wineime-wineprefix ""
  '(wineime-bridge)
  '(string ".*")
  (N_ "WINEPREFIX")
  (N_ "Wine prefix where the IME is installed, such as ~/.wine-atok. Empty means the environment's or ~/.wine."))

(define-custom 'wineime-bridge-path (string-append (sys-pkglibdir)
                                                   "/wineime-bridge.exe")
  '(wineime-bridge)
  '(pathname regular-file)
  (N_ "Path of wineime-bridge.exe")
  (N_ "long description will be here."))

(define-custom 'wineime-bridge-options ""
  '(wineime-bridge)
  '(string ".*")
  (N_ "Options of wineime-bridge.exe")
  (N_ "Separated by spaces, such as --hkl=E0200411"))

(define-custom 'wineime-wine-locale "ja_JP.UTF-8"
  '(wineime-bridge)
  '(string ".*")
  (N_ "Locale of Wine")
  (N_ "LANG and LC_ALL for Wine. The IME needs a Japanese locale."))

(define-custom 'wineime-wine-display ""
  '(wineime-bridge)
  '(string ".*")
  (N_ "DISPLAY of Wine")
  (N_ "X display where Wine opens the hidden windows. Empty means the environment's."))

(define-custom 'wineime-winedebug "-all"
  '(wineime-bridge)
  '(string ".*")
  (N_ "WINEDEBUG of Wine")
  (N_ "Wine writes its messages to the standard error of the application. Empty means the environment's."))

(define-custom 'wineime-ime-timeout 5000
  '(wineime-bridge)
  '(integer 100 60000)
  (N_ "Timeout of the IME (milliseconds)")
  (N_ "The bridge gives up and exits when the IME doesn't return from a request in this time."))

(define-custom 'wineime-ime-load-timeout 30000
  '(wineime-bridge)
  '(integer 1000 300000)
  (N_ "Timeout of loading the IME (milliseconds)")
  (N_ "The same for loading the IME when the bridge starts."))
