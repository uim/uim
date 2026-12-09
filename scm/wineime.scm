;;; wineime.scm: Windows IME such as ATOK through Wine for uim.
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

;;; This module drives an IMM32 IME of Windows, such as ATOK, through
;;; wineime-bridge.exe that runs on Wine (see wineime/README.md). The bridge
;;; speaks line oriented S-expressions as uim-mozc-helper does, so
;;; everything here is plain Scheme: no native plugin is needed.
;;;
;;; uim turns the IME on and off by itself, so that no key goes
;;; through Wine while it is off. While it is on, every key goes to
;;; the IME, which interprets it with its own key bindings.

(require-extension (srfi 1 2 48))

(require "util.scm")
(require "process.scm")
(require "fileio.scm")
(require-custom "generic-key-custom.scm")
(require-custom "wineime-custom.scm")
(require-custom "wineime-key-custom.scm")

(define wineime-protocol-version 1)

;;; ------------------------------------------------------------------
;;; bridge process

(define wineime-bridge-rec-spec
  '((in-fd      #f)   ; fd to read responses
    (out-fd     #f)   ; fd to write requests
    (event-id   0)
    (generation 0)    ; tells the contexts of an old bridge
    (hello      ()))) ; the response to Hello
(define-record 'wineime-bridge wineime-bridge-rec-spec)

;; The bridge is shared by all contexts.
(define wineime-bridge #f)
;; Set when the bridge didn't start. Turning the input method on
;; tries again.
(define wineime-bridge-failed? #f)
(define wineime-bridge-starts 0)
;; Set when the bridge was found gone before a request was written, so
;; that the request can go to a new bridge.
(define wineime-bridge-exited? #f)

(define (wineime-ref key alist)
  (and (list? alist)
       (assq-cdr key alist)))

(define (wineime-read-sexp str)
  (guard (err (#t #f))
    (read (open-input-string str))))

;; How long uim waits for a response, in milliseconds. The bridge
;; answers with a timeout error before that, unless Wine itself
;; hangs.
(define (wineime-request-wait)
  (+ wineime-ime-timeout 5000))

;; Hello also waits for Wine to start, and for wineboot to update the
;; prefix after Wine has been upgraded.
(define (wineime-hello-wait)
  (+ wineime-ime-load-timeout 30000))

;; Writes STR. Returns #f if the bridge is gone: file-write fails
;; instead of SIGPIPE.
(define (wineime-bridge-write bridge str)
  (let loop ((buf (string->file-buf str)))
    (or (null? buf)
        (let ((n (file-write (wineime-bridge-out-fd bridge) buf)))
          (and (integer? n)
               (> n 0)
               (loop (list-tail buf n)))))))

;; Returns a line, or #f at the end of the stream or after TIMEOUT
;; milliseconds without anything to read. file-read-line of fileio.scm
;; takes milliseconds for a response, a character at a time, so this
;; reads what is there at once: the bridge writes a response, one
;; line, with one write after each request, and nothing else.
(define (wineime-bridge-read-line bridge timeout)
  (let ((fd (wineime-bridge-in-fd bridge)))
    (let loop ((bytes '()))
      (let ((buf (and (file-ready? (list fd) timeout)
                      (file-read fd 65536))))
        (if (not (pair? buf))
            #f
            (let ((bytes (if (null? bytes) buf (append bytes buf))))
              (if (memv #\newline buf)
                  (let* ((str (file-buf->string bytes))
                         (end (string-contains str "\n" 0)))
                    (substring str 0 end))
                  (loop bytes))))))))

;; Closing the standard input of the bridge makes it exit.
(define (wineime-bridge-close bridge)
  (guard (err (#t #f))
    (file-close (wineime-bridge-in-fd bridge)))
  (guard (err (#t #f))
    (file-close (wineime-bridge-out-fd bridge)))
  (if (eq? wineime-bridge bridge)
      (set! wineime-bridge #f)))

(define (wineime-bridge-lost bridge message)
  (uim-notify-fatal message)
  (wineime-bridge-close bridge)
  #f)

;; Sends BODY, a request without the event ID, and returns the
;; response alist, which may be an error. Returns #f and closes the
;; bridge when it is gone, broken or timed out.
(define (wineime-bridge-exchange bridge body timeout)
  (let* ((event-id (wineime-bridge-event-id bridge))
         (request (cons event-id body)))
    (wineime-bridge-set-event-id! bridge (+ event-id 1))
    (set! wineime-bridge-exited? #f)
    ;; write-to-string escapes newlines in strings, so the request
    ;; stays on one line.
    (if (not (wineime-bridge-write bridge
                                   (string-append (write-to-string request)
                                                  "\n")))
        (begin
          (set! wineime-bridge-exited? #t)
          (uim-notify-info (_ "uim-wineime: wineime-bridge has exited"))
          (wineime-bridge-close bridge)
          #f)
        (let* ((line (wineime-bridge-read-line bridge timeout))
               (response (and line (wineime-read-sexp line))))
          (cond
           ((not line)
            (wineime-bridge-lost bridge
                                 (_ "uim-wineime: wineime-bridge doesn't answer")))
           ((not (and (list? response)
                      (eqv? (wineime-ref 'event-id response) event-id)))
            (wineime-bridge-lost bridge
                                 (_ "uim-wineime: broken response from wineime-bridge")))
           ;; The bridge exits after this.
           ((eq? (wineime-ref 'error response) 'timeout)
            (wineime-bridge-lost bridge
                                 (format "uim-wineime: ~a"
                                         (or (wineime-ref 'message response)
                                             "timeout"))))
           (else
            response))))))

(define (wineime-expand-home path)
  (let ((home (getenv "HOME")))
    (if (and home
             (>= (string-length path) 2)
             (string=? (substring path 0 2) "~/"))
        (string-append home (substring path 1 (string-length path)))
        path)))

(define (wineime-words str)
  (filter (lambda (word)
            (not (string=? word "")))
          (string-split str " ")))

(define (wineime-bridge-arguments)
  (append
   (list (string-append "--timeout=" (number->string wineime-ime-timeout))
         (string-append "--hello-timeout="
                        (number->string wineime-ime-load-timeout)))
   (wineime-words wineime-bridge-options)))

(define (wineime-env-assignment name value)
  (if (string=? value "")
      '()
      (list (string-append name "=" value))))

;; process-io can't set the environment, so env(1) sets it for Wine.
;; XMODIFIERS=@im=none keeps Wine's own IME away from uim, which
;; would otherwise take the keys back from the bridge.
(define (wineime-bridge-argv)
  (append
   (list "/usr/bin/env")
   (wineime-env-assignment "WINEPREFIX"
                           (wineime-expand-home wineime-wineprefix))
   (wineime-env-assignment "LANG" wineime-wine-locale)
   (wineime-env-assignment "LC_ALL" wineime-wine-locale)
   (wineime-env-assignment "DISPLAY" wineime-wine-display)
   (wineime-env-assignment "WINEDEBUG" wineime-winedebug)
   (list "XMODIFIERS=@im=none"
         wineime-wine-command
         (wineime-expand-home wineime-bridge-path))
   (wineime-bridge-arguments)))

(define (wineime-bridge-start)
  (let* ((argv (wineime-bridge-argv))
         (fds (process-io (car argv) argv)))
    (if (not fds)
        (begin
          (uim-notify-fatal (format (_ "uim-wineime: cannot start ~a")
                                    (car argv)))
          #f)
        (let ((bridge (wineime-bridge-new)))
          (wineime-bridge-set-in-fd! bridge (car fds))
          (wineime-bridge-set-out-fd! bridge (cdr fds))
          (set! wineime-bridge-starts (+ wineime-bridge-starts 1))
          (wineime-bridge-set-generation! bridge wineime-bridge-starts)
          ;; The bridge stays silent until it is greeted, so that
          ;; process-io doesn't misread an unsolicited banner.
          (let ((hello (wineime-bridge-exchange bridge '(Hello)
                                                (wineime-hello-wait))))
            (cond
             ((not hello)
              #f)
             ((wineime-ref 'error hello)
              (wineime-bridge-lost
               bridge
               (format "uim-wineime: ~a"
                       (or (wineime-ref 'message hello)
                           (wineime-ref 'error hello)))))
             ((not (eq? (wineime-ref 'uim-wineime-bridge hello) #t))
              (wineime-bridge-lost bridge
                                   (format (_ "uim-wineime: ~a isn't wineime-bridge")
                                           (car argv))))
             ((not (eqv? (wineime-ref 'protocol hello)
                         wineime-protocol-version))
              (wineime-bridge-lost bridge
                                   (format (_ "uim-wineime: wineime-bridge speaks protocol ~a, not ~a")
                                           (wineime-ref 'protocol hello)
                                           wineime-protocol-version)))
             (else
              (wineime-bridge-set-hello! bridge hello)
              bridge)))))))

(define (wineime-bridge-ensure)
  (or wineime-bridge
      (and (not wineime-bridge-failed?)
           ;; Wine as root would make a prefix of root, or refuse the
           ;; one of the user.
           (not (= (getuid) 0))
           (let ((bridge (wineime-bridge-start)))
             (if bridge
                 (set! wineime-bridge bridge)
                 (set! wineime-bridge-failed? #t))
             bridge))))

;;; ------------------------------------------------------------------
;;; context

(define wineime-context-rec-spec
  (append
   context-rec-spec
   (list
    (list 'ctx-id          #f)  ; context ID in the bridge
    (list 'generation      0)   ; of the bridge that has CTX-ID
    (list 'on              #f)
    (list 'mode            'hiragana) ; input mode of the IME while on
    (list 'input-rule      'roman)    ; roman or kana
    (list 'has-preedit     #f)
    (list 'cand-shown      #f)
    (list 'cand-items      #f)  ; vector of the candidates shown
    (list 'cand-page-size  9)
    (list 'cand-selected   #f)
    (list 'passed-keys     ())  ; keys whose press went to the application
    (list 'consumed        #f))))
(define-record 'wineime-context wineime-context-rec-spec)
(define wineime-context-new-internal wineime-context-new)

(define wineime-input-modes
  '(hiragana katakana half-katakana full-ascii half-ascii))

(define (wineime-context-ready? wc)
  (and (wineime-context-ctx-id wc)
       wineime-bridge
       (= (wineime-context-generation wc)
          (wineime-bridge-generation wineime-bridge))))

;; Forgets what the IME showed, when the bridge is gone with it.
(define (wineime-clear wc)
  (if (wineime-context-has-preedit wc)
      (begin
        (context-update-preedit wc '())
        (wineime-context-set-has-preedit! wc #f)))
  (wineime-hide-candidates wc))

;; Sends BODY, a request without the context ID, such as
;; (PressKey 97 ()), and returns the output alist, or #f.
(define (wineime-context-request wc body)
  (let ((response (wineime-bridge-exchange
                   wineime-bridge
                   (cons (car body)
                         (cons (wineime-context-ctx-id wc) (cdr body)))
                   (wineime-request-wait))))
    (cond
     ((not response)
      (wineime-clear wc)
      #f)
     ((wineime-ref 'error response)
      (if (eq? (wineime-ref 'error response) 'no-context)
          (wineime-context-set-ctx-id! wc #f))
      (uim-notify-info (format "uim-wineime: ~a"
                               (or (wineime-ref 'message response)
                                   (wineime-ref 'error response))))
      #f)
     (else
      (or (wineime-ref 'output response) '())))))

;; Makes a context in the bridge, starting the bridge if needed.
;; A new bridge after the old one is gone gets the input mode back.
(define (wineime-context-ensure! wc)
  (or (wineime-context-ready? wc)
      (let* ((bridge (wineime-bridge-ensure))
             (response (and bridge
                            (wineime-bridge-exchange bridge '(CreateContext)
                                                     (wineime-request-wait))))
             (ctx-id (wineime-ref 'context-id response)))
        (cond
         ((not response)
          #f)
         ((not (integer? ctx-id))
          (uim-notify-info (format "uim-wineime: ~a"
                                   (or (wineime-ref 'message response)
                                       (wineime-ref 'error response))))
          #f)
         (else
          (wineime-context-set-ctx-id! wc ctx-id)
          (wineime-context-set-generation! wc (wineime-bridge-generation bridge))
          (wineime-clear wc)
          (let* ((output (wineime-ref 'output response))
                 (mode (wineime-ref 'mode output))
                 (rule (wineime-context-input-rule wc)))
            (if (and (memq (wineime-context-mode wc) wineime-input-modes)
                     (not (eq? (wineime-ref 'input-mode mode)
                               (wineime-context-mode wc))))
                (wineime-context-request
                 wc (list 'SetConversionMode (wineime-context-mode wc))))
            ;; The IME may keep its input rule across processes.
            (if (not (eq? (wineime-ref 'roman mode) (eq? rule 'roman)))
                (wineime-context-request wc (list 'SetInputRule rule))))
          #t)))))

(define (wineime-context-send wc body)
  (and (wineime-context-ensure! wc)
       (or (wineime-context-request wc body)
           ;; The bridge had exited before this request: send it to a
           ;; new one.
           (and wineime-bridge-exited?
                (wineime-context-ensure! wc)
                (wineime-context-request wc body)))))

;; Sends BODY only if the context is in the bridge already, and
;; shows the output.
(define (wineime-context-send-if-ready wc body)
  (if (wineime-context-ready? wc)
      (let ((output (wineime-context-request wc body)))
        (if output
            (wineime-update wc output))
        output)
      #f))

;;; ------------------------------------------------------------------
;;; output handling

(define (wineime-update-result wc output)
  (let ((result (wineime-ref 'result output)))
    (if (and (string? result)
             (not (string=? result "")))
        (im-commit wc result))))

(define (wineime-target-segment? segment)
  (memq (car segment) '(target-converted target-notconverted)))

;; The segment being converted is highlighted, and holds the cursor.
(define (wineime-segment-attr segment)
  (if (wineime-target-segment? segment)
      (bitwise-ior preedit-reverse preedit-cursor)
      preedit-underline))

;; Returns a list of (attr . str) for context-update-preedit. The
;; cursor is a position in characters (code points).
(define (wineime-compose-preedit preedit)
  (let ((segments (filter (lambda (segment)
                            (and (pair? segment)
                                 (string? (cdr segment))
                                 (not (string=? (cdr segment) ""))))
                          (or (wineime-ref 'segments preedit) '())))
        (cursor (or (wineime-ref 'cursor preedit) 0))
        (cursor-seg (cons preedit-cursor "")))
    (if (any wineime-target-segment? segments)
        (map (lambda (segment)
               (cons (wineime-segment-attr segment) (cdr segment)))
             segments)
        (let loop ((segments segments)
                   (pos 0)
                   (placed? #f)
                   (segs '()))
          (if (null? segments)
              (reverse (if placed? segs (cons cursor-seg segs)))
              (let* ((segment (car segments))
                     (attr (wineime-segment-attr segment))
                     (str (cdr segment))
                     (end (+ pos (string-length str))))
                (cond
                 ((or placed? (< cursor pos) (>= cursor end))
                  (loop (cdr segments) end placed?
                        (cons (cons attr str) segs)))
                 ((= cursor pos)
                  (loop (cdr segments) end #t
                        (cons (cons attr str)
                              (cons cursor-seg segs))))
                 (else
                  (let ((n (- cursor pos)))
                    (loop (cdr segments) end #t
                          (cons (cons attr
                                      (substring str n (string-length str)))
                                (cons cursor-seg
                                      (cons (cons attr (substring str 0 n))
                                            segs)))))))))))))

(define (wineime-update-preedit wc output)
  (let ((preedit (wineime-ref 'preedit output)))
    (cond
     (preedit
      (context-update-preedit wc (wineime-compose-preedit preedit))
      (wineime-context-set-has-preedit! wc #t))
     ((wineime-context-has-preedit wc)
      (context-update-preedit wc '())
      (wineime-context-set-has-preedit! wc #f)))))

(define (wineime-hide-candidates wc)
  (if (wineime-context-cand-shown wc)
      (begin
        (wineime-context-set-cand-shown! wc #f)
        (wineime-context-set-cand-items! wc #f)
        (wineime-context-set-cand-selected! wc #f)
        (im-deactivate-candidate-selector wc))))

;; The candidates to show, or #f. The predictions of what is being
;; typed aren't shown.
(define (wineime-shown-candidates output)
  (let ((candidates (wineime-ref 'candidates output)))
    (and candidates
         (pair? (wineime-ref 'items candidates))
         (not (eq? (wineime-ref 'kind candidates) 'prediction))
         candidates)))

;; The bridge returns the whole list every time, so the candidate
;; window is opened again only when the list changes.
(define (wineime-update-candidates wc output)
  (let ((candidates (wineime-shown-candidates output)))
    (if (not candidates)
        (wineime-hide-candidates wc)
        (let* ((items (list->vector (wineime-ref 'items candidates)))
               (nr (vector-length items))
               (page-size (let ((size (wineime-ref 'page-size candidates)))
                            (if (and (integer? size) (> size 0)) size 9)))
               (selected (wineime-ref 'selected candidates)))
          (if (not (and (wineime-context-cand-shown wc)
                        (= page-size (wineime-context-cand-page-size wc))
                        (equal? items (wineime-context-cand-items wc))))
              (begin
                ;; get-candidate is called back from here
                (wineime-context-set-cand-items! wc items)
                (wineime-context-set-cand-page-size! wc page-size)
                (wineime-context-set-cand-shown! wc #t)
                (wineime-context-set-cand-selected! wc #f)
                (im-activate-candidate-selector wc nr page-size)))
          (if (and (integer? selected)
                   (< -1 selected nr)
                   (not (eqv? selected (wineime-context-cand-selected wc))))
              (begin
                (wineime-context-set-cand-selected! wc selected)
                (im-select-candidate wc selected)))))))

;; The IME may turn itself off with its own keys.
(define (wineime-update-mode wc output)
  (let* ((mode (wineime-ref 'mode output))
         (input-mode (wineime-ref 'input-mode mode)))
    (if (memq input-mode wineime-input-modes)
        (wineime-context-set-mode! wc input-mode))
    (if (and mode
             (not (wineime-ref 'open mode))
             (wineime-context-on wc)
             (not (wineime-context-has-preedit wc)))
        (wineime-context-set-on! wc #f))))

(define (wineime-update wc output)
  (wineime-context-set-consumed! wc (wineime-ref 'consumed output))
  (wineime-update-result wc output)
  (wineime-update-preedit wc output)
  (wineime-update-candidates wc output)
  (wineime-update-mode wc output))

;;; ------------------------------------------------------------------
;;; key translation

;; Kana input: ASCII character -> kana for a Japanese keyboard. The
;; same as mozc-kana-map-jp.
(define wineime-kana-map-jp
  '((#\1 . "ぬ") (#\! . "ぬ") (#\2 . "ふ") (#\" . "ふ")
    (#\3 . "あ") (#\# . "ぁ") (#\4 . "う") (#\$ . "ぅ")
    (#\5 . "え") (#\% . "ぇ") (#\6 . "お") (#\& . "ぉ")
    (#\7 . "や") (#\' . "ゃ") (#\8 . "ゆ") (#\( . "ゅ")
    (#\9 . "よ") (#\) . "ょ") (#\0 . "わ") (#\~ . "を")
    (#\- . "ほ") (#\= . "ほ") (#\^ . "へ") (#\| . "ー")
    (#\q . "た") (#\Q . "た") (#\w . "て") (#\W . "て")
    (#\e . "い") (#\E . "ぃ") (#\r . "す") (#\R . "す")
    (#\t . "か") (#\T . "か") (#\y . "ん") (#\Y . "ん")
    (#\u . "な") (#\U . "な") (#\i . "に") (#\I . "に")
    (#\o . "ら") (#\O . "ら") (#\p . "せ") (#\P . "せ")
    (#\@ . "゛") (#\` . "゛") (#\[ . "゜") (#\{ . "「")
    (#\a . "ち") (#\A . "ち") (#\s . "と") (#\S . "と")
    (#\d . "し") (#\D . "し") (#\f . "は") (#\F . "は")
    (#\g . "き") (#\G . "き") (#\h . "く") (#\H . "く")
    (#\j . "ま") (#\J . "ま") (#\k . "の") (#\K . "の")
    (#\l . "り") (#\L . "り") (#\; . "れ") (#\+ . "れ")
    (#\: . "け") (#\* . "け") (#\] . "む") (#\} . "」")
    (#\z . "つ") (#\Z . "っ") (#\x . "さ") (#\X . "さ")
    (#\c . "そ") (#\C . "そ") (#\v . "ひ") (#\V . "ひ")
    (#\b . "こ") (#\B . "こ") (#\n . "み") (#\N . "み")
    (#\m . "も") (#\M . "も") (#\, . "ね") (#\< . "、")
    (#\. . "る") (#\> . "。") (#\/ . "め") (#\? . "・")
    (#\_ . "ろ") (#\\ . "ろ")))

;; Kana input: ASCII character -> kana for a US keyboard. The same as
;; mozc-kana-map-us.
(define wineime-kana-map-us
  '((#\` . "ろ") (#\~ . "ろ") (#\1 . "ぬ") (#\! . "ぬ")
    (#\2 . "ふ") (#\@ . "ふ") (#\3 . "あ") (#\# . "ぁ")
    (#\4 . "う") (#\$ . "ぅ") (#\5 . "え") (#\% . "ぇ")
    (#\6 . "お") (#\^ . "ぉ") (#\7 . "や") (#\& . "ゃ")
    (#\8 . "ゆ") (#\* . "ゅ") (#\9 . "よ") (#\( . "ょ")
    (#\0 . "わ") (#\) . "を") (#\- . "ほ") (#\_ . "ー")
    (#\= . "へ") (#\+ . "へ")
    (#\q . "た") (#\Q . "た") (#\w . "て") (#\W . "て")
    (#\e . "い") (#\E . "ぃ") (#\r . "す") (#\R . "す")
    (#\t . "か") (#\T . "か") (#\y . "ん") (#\Y . "ん")
    (#\u . "な") (#\U . "な") (#\i . "に") (#\I . "に")
    (#\o . "ら") (#\O . "ら") (#\p . "せ") (#\P . "せ")
    (#\[ . "゛") (#\{ . "「") (#\] . "゜") (#\} . "」")
    (#\\ . "む") (#\| . "ー")
    (#\a . "ち") (#\A . "ち") (#\s . "と") (#\S . "と")
    (#\d . "し") (#\D . "し") (#\f . "は") (#\F . "は")
    (#\g . "き") (#\G . "き") (#\h . "く") (#\H . "く")
    (#\j . "ま") (#\J . "ま") (#\k . "の") (#\K . "の")
    (#\l . "り") (#\L . "り") (#\; . "れ") (#\: . "れ")
    (#\' . "け") (#\" . "け")
    (#\z . "つ") (#\Z . "っ") (#\x . "さ") (#\X . "さ")
    (#\c . "そ") (#\C . "そ") (#\v . "ひ") (#\V . "ひ")
    (#\b . "こ") (#\B . "こ") (#\n . "み") (#\N . "み")
    (#\m . "も") (#\M . "も") (#\, . "ね") (#\< . "、")
    (#\. . "る") (#\> . "。") (#\/ . "め") (#\? . "・")))

;; The kana of KEY for the kana input, or #f. The yen key of a
;; Japanese keyboard is "ー" only when it comes as the yen key symbol:
;; its backslash can't be told from the one of the "ろ" key.
(define (wineime-kana-string key)
  (let ((jp? (not (eq? wineime-keyboard-type-for-kana-input-method
                       'us-keyboard))))
    (cond
     ((eq? key 'yen)
      (and jp? "ー"))
     ((and (integer? key) (< 32 key 127))
      (safe-cdr (assv (integer->char key)
                      (if jp? wineime-kana-map-jp wineime-kana-map-us))))
     (else
      #f))))

;; In the kana input, the key goes to the IME as its kana, which the
;; bridge types with the key of the kana layout of a Japanese keyboard.
;; IMEs that take the character, such as ATOK, get the kana, and those
;; that take the key, such as mzimeja, get the key in their kana input
;; mode (SetInputRule). Returns the code point of the kana, or #f.
(define (wineime-kana-key wc key key-state)
  (and (eq? (wineime-context-input-rule wc) 'kana)
       (memq (wineime-context-mode wc) '(hiragana katakana half-katakana))
       (not (control-key-mask key-state))
       (not (alt-key-mask key-state))
       (let ((kana (wineime-kana-string key)))
         (and kana
              (char->integer (car (string->list kana)))))))

(define (wineime-modifiers key-state)
  (append (if (shift-key-mask key-state) '(shift) '())
          (if (control-key-mask key-state) '(ctrl) '())
          (if (alt-key-mask key-state) '(alt) '())
          (if (meta-key-mask key-state) '(meta) '())
          (if (super-key-mask key-state) '(super) '())
          (if (hyper-key-mask key-state) '(hyper) '())))

;; Sends the key to the IME. Returns #t if the IME consumed it. The
;; bridge knows the key symbols of uim.
(define (wineime-send-key wc key key-state)
  (let* ((kana (wineime-kana-key wc key key-state))
         (output (wineime-context-send
                  wc
                  ;; The kana carries its Shift.
                  (if kana
                      (list 'PressKey kana '())
                      (list 'PressKey key (wineime-modifiers key-state))))))
    (and output
         (begin
           (wineime-update wc output)
           (wineime-context-consumed wc)))))

;;; ------------------------------------------------------------------
;;; commands

(define (wineime-submit wc)
  (if (wineime-context-has-preedit wc)
      (wineime-context-send-if-ready wc '(Submit))))

(define (wineime-cancel wc)
  (if (wineime-context-has-preedit wc)
      (wineime-context-send-if-ready wc '(Cancel))))

;; Starts the bridge if needed. A failed start is tried again here.
(define (wineime-set-on wc)
  (set! wineime-bridge-failed? #f)
  (let ((output (wineime-context-send wc '(SetOpen #t))))
    (if output
        (begin
          (wineime-context-set-on! wc #t)
          (wineime-update wc output)
          #t)
        #f)))

;; Doesn't start the bridge only to turn it off.
(define (wineime-set-off wc)
  (wineime-submit wc)
  (wineime-context-set-on! wc #f)
  (wineime-context-send-if-ready wc '(SetOpen #f)))

(define (wineime-set-mode wc mode)
  (cond
   ((eq? mode 'direct)
    (wineime-set-off wc))
   ((or (wineime-context-on wc)
        (wineime-set-on wc))
    (let ((output (wineime-context-send wc (list 'SetConversionMode mode))))
      (if output
          (wineime-update wc output))))))

(define (wineime-set-input-rule wc rule)
  (wineime-context-set-input-rule! wc rule)
  ;; A new context in the bridge gets the rule anyway.
  (wineime-context-send-if-ready wc (list 'SetInputRule rule)))

(define (wineime-kana-toggle wc)
  (case (wineime-context-mode wc)
    ((hiragana)
     (wineime-set-mode wc 'katakana)
     #t)
    ((katakana)
     (wineime-set-mode wc 'hiragana)
     #t)
    (else
     #f)))

;;; ------------------------------------------------------------------
;;; actions and widgets

;; The labels are in Japanese as in the other Japanese input methods.
(define (wineime-register-input-mode-action name indication mode)
  (register-action name
                   (lambda (wc) indication)
                   (lambda (wc)
                     (and (wineime-context-on wc)
                          (eq? (wineime-context-mode wc) mode)))
                   (lambda (wc)
                     (wineime-set-mode wc mode))))

(wineime-register-input-mode-action 'action_wineime_hiragana
                                    '(ja_hiragana
                                      "あ"
                                      "ひらがな"
                                      "ひらがな入力モード")
                                    'hiragana)

(wineime-register-input-mode-action 'action_wineime_katakana
                                    '(ja_katakana
                                      "ア"
                                      "カタカナ"
                                      "カタカナ入力モード")
                                    'katakana)

(wineime-register-input-mode-action 'action_wineime_halfkana
                                    '(ja_halfkana
                                      "ｱ"
                                      "半角カタカナ"
                                      "半角カタカナ入力モード")
                                    'half-katakana)

(wineime-register-input-mode-action 'action_wineime_halfwidth_alnum
                                    '(ja_halfwidth_alnum
                                      "a"
                                      "半角英数"
                                      "半角英数入力モード")
                                    'half-ascii)

(wineime-register-input-mode-action 'action_wineime_fullwidth_alnum
                                    '(ja_fullwidth_alnum
                                      "Ａ"
                                      "全角英数"
                                      "全角英数入力モード")
                                    'full-ascii)

(register-action 'action_wineime_direct
                 (lambda (wc)
                   '(ja_direct
                     "-"
                     "直接入力"
                     "直接(無変換)入力モード"))
                 (lambda (wc)
                   (not (wineime-context-on wc)))
                 (lambda (wc)
                   (wineime-set-mode wc 'direct)))

(define (wineime-register-input-rule-action name indication rule)
  (register-action name
                   (lambda (wc) indication)
                   (lambda (wc)
                     (eq? (wineime-context-input-rule wc) rule))
                   (lambda (wc)
                     (wineime-set-input-rule wc rule))))

(wineime-register-input-rule-action 'action_wineime_roma
                                    '(ja_romaji
                                      "Ｒ"
                                      "ローマ字"
                                      "ローマ字入力モード")
                                    'roman)

(wineime-register-input-rule-action 'action_wineime_kana
                                    '(ja_kana
                                      "か"
                                      "かな"
                                      "かな入力モード")
                                    'kana)

;; Update widget definitions based on action configurations. The
;; procedure is needed for on-the-fly reconfiguration involving the
;; custom API
(define wineime-configure-widgets
  (lambda ()
    (register-widget 'widget_wineime_input_mode
                     (activity-indicator-new wineime-input-mode-actions)
                     (actions-new wineime-input-mode-actions))
    (register-widget 'widget_wineime_kana_input_method
                     (activity-indicator-new wineime-kana-input-method-actions)
                     (actions-new wineime-kana-input-method-actions))
    (context-list-replace-widgets! 'wineime wineime-widgets)))

;;; ------------------------------------------------------------------
;;; handlers

;; The bridge starts when the input method is turned on, not here.
(define wineime-context-new
  (lambda (id im)
    (let ((wc (wineime-context-new-internal id im)))
      (wineime-context-set-widgets! wc wineime-widgets)
      wc)))

(define wineime-init-handler
  (lambda (id im arg)
    (wineime-context-new id im)))

(define wineime-release-handler
  (lambda (wc)
    (if (wineime-context-ready? wc)
        (wineime-bridge-exchange wineime-bridge
                                 (list 'DeleteContext (wineime-context-ctx-id wc))
                                 (wineime-request-wait)))
    (wineime-context-set-ctx-id! wc #f)
    #f))

;; The release of a key goes where its press went.
(define (wineime-pass wc key)
  (if (not (memv key (wineime-context-passed-keys wc)))
      (wineime-context-set-passed-keys! wc (cons key (wineime-context-passed-keys wc))))
  (im-commit-raw wc))

(define (wineime-proc-on wc key key-state)
  (cond
   ((and (wineime-off-key? key key-state)
         (not (wineime-context-has-preedit wc)))
    (wineime-set-off wc))
   ;; The IME doesn't use them.
   ((or (meta-key-mask key-state)
        (super-key-mask key-state)
        (hyper-key-mask key-state))
    (if (not (wineime-context-has-preedit wc))
        (wineime-pass wc key)))
   ((and (wineime-kana-toggle-key? key key-state)
         (not (wineime-context-has-preedit wc))
         (wineime-kana-toggle wc))
    #f)
   ((not (wineime-context-ensure! wc))
    ;; The bridge can't start: give up being on.
    (wineime-context-set-on! wc #f)
    (wineime-pass wc key))
   ((wineime-send-key wc key key-state)
    #f)
   (else
    (wineime-pass wc key))))

(define wineime-press-key-handler
  (lambda (wc key key-state)
    (cond
     ((wineime-context-on wc)
      (wineime-proc-on wc key key-state))
     ((wineime-on-key? key key-state)
      (wineime-set-on wc))
     (else
      (wineime-pass wc key)))))

;; The IME gets no key release: ATOK did all the work on key presses
;; in the tests, and every release would cost a round trip to Wine.
(define wineime-release-key-handler
  (lambda (wc key key-state)
    (if (or (ichar-control? key)
            (not (wineime-context-on wc))
            (memv key (wineime-context-passed-keys wc)))
        (begin
          (wineime-context-set-passed-keys!
           wc (delete key (wineime-context-passed-keys wc) eqv?))
          (im-commit-raw wc)))))

(define wineime-reset-handler
  (lambda (wc)
    (wineime-cancel wc)))

;; What is being composed goes to the application that loses the
;; focus, as karukan does.
(define wineime-focus-out-handler
  (lambda (wc)
    (wineime-submit wc)))

(define wineime-displace-handler
  (lambda (wc)
    (wineime-submit wc)))

(define wineime-get-candidate-handler
  (lambda (wc idx accel-enum-hint)
    (let ((items (wineime-context-cand-items wc))
          (page-size (wineime-context-cand-page-size wc)))
      (if (and items (< -1 idx (vector-length items)))
          (list (vector-ref items idx)
                (number->string (+ (remainder idx page-size) 1))
                "")
          (list "" "" "")))))

;; uim reports every move of the highlight here. The bridge moves the
;; IME's highlight without committing the candidate.
(define wineime-set-candidate-index-handler
  (lambda (wc idx)
    (if (and (wineime-context-cand-shown wc)
             (not (eqv? idx (wineime-context-cand-selected wc))))
        (begin
          (wineime-context-set-cand-selected! wc idx)
          (wineime-context-send-if-ready wc (list 'SelectCandidate idx))))))

(wineime-configure-widgets)

(register-im
 'wineime
 "ja"
 "UTF-8"
 wineime-im-name-label
 wineime-im-short-desc
 #f
 wineime-init-handler
 wineime-release-handler
 context-mode-handler
 wineime-press-key-handler
 wineime-release-key-handler
 wineime-reset-handler
 wineime-get-candidate-handler
 wineime-set-candidate-index-handler
 context-prop-activate-handler
 #f
 #f
 wineime-focus-out-handler
 #f
 wineime-displace-handler
)
