# Writing an input method

An input method of uim is a module written in Scheme. It registers
itself with `register-im` and handles the keys with the procedures
that it passes to `register-im`. A module can also have a dynamic
library written in C. See [plugin.md](plugin.md) for it.

This document is for developers of input methods.

## Example

`upcase.scm` is an input method that types upper case letters. The
letters are shown as the preedit until Return commits them:

```scheme
;; The text that is being typed.
(define upcase-context-rec-spec
  (append context-rec-spec
          '((text ""))))
(define-record 'upcase-context upcase-context-rec-spec)

(define (upcase-init-handler uc im arg)
  (upcase-context-new uc im))

(define (upcase-update-preedit c)
  (let ((text (upcase-context-text c)))
    (context-update-preedit
     c
     (if (string=? text "")
         '()
         (list (cons preedit-underline text)
               (cons preedit-cursor ""))))))

(define (upcase-commit c)
  (im-commit c (upcase-context-text c))
  (upcase-context-set-text! c ""))

(define (upcase-key-press-handler c key state)
  (let ((text (upcase-context-text c)))
    (cond
     ((and (integer? key)
           (ichar-alphabetic? key)
           (not (control-key-mask state)))
      (upcase-context-set-text!
       c
       (string-append text (charcode->string (ichar-upcase key)))))
     ((string=? text "")
      ;; Nothing is being typed: the application gets the key.
      (im-commit-raw c))
     ((eq? key 'return)
      (upcase-commit c))
     ((eq? key 'backspace)
      (upcase-context-set-text!
       c
       (substring text 0 (- (string-length text) 1))))
     ((eq? key 'escape)
      (upcase-context-set-text! c ""))
     (else
      (upcase-commit c)
      (im-commit-raw c)))
    (upcase-update-preedit c)))

(define (upcase-key-release-handler c key state)
  (im-commit-raw c))

(define (upcase-reset-handler c)
  (upcase-context-set-text! c ""))

(register-im
 'upcase
 "en"
 "UTF-8"
 "Upcase"
 "Types upper case letters"
 #f
 upcase-init-handler
 #f
 context-mode-handler
 upcase-key-press-handler
 upcase-key-release-handler
 upcase-reset-handler
 #f
 #f
 context-prop-activate-handler
 #f
 #f
 #f
 #f
 #f)
```

Install it to `~/.uim.d/plugin/` and register it:

```console
$ cp upcase.scm ~/.uim.d/plugin/
$ uim-module-manager --register upcase --path ~/.uim.d/plugin
```

`register-im` registers an input method only when its name is in
`enabled-im-list`, which is made from the registered modules. So an
input method isn't available before its module is registered. If you
have changed "Enabled input methods" of uim-pref, add "Upcase" there
too. See [plugin.md](plugin.md) for installing a module for all users.

## `register-im`

`register-im` takes the following arguments in this order. Pass `#f`
for a handler that the input method doesn't need.

| Argument | Description |
| --- | --- |
| `name` | The name of the input method such as `'upcase`. |
| `lang` | The language such as `"ja"`. `"*"` is for all the languages. It is used to choose the default input method for the locale. |
| `encoding` | The encoding of the strings of the input method such as `"UTF-8"`. |
| `name-label` | The name shown to users. |
| `short-desc` | The description shown to users. |
| `init-arg` | Passed to `init` as is. |
| `init` | `(init uc im arg)`: Returns a new context for `uc`, the context of libuim. The other handlers get it as `c`. |
| `release` | `(release c)`: Called when the context is released. |
| `mode` | `(mode c mode)`: Called when a mode is chosen. `context-mode-handler` uses the actions. See [action.md](action.md). |
| `key-press` | `(key-press c key state)`: Called when a key is pressed. |
| `key-release` | `(key-release c key state)`: Called when a key is released. |
| `reset` | `(reset c)`: Returns to the neutral state. It must not commit or update the preedit: the bridge clears the preedit. |
| `get-candidate` | `(get-candidate c index accel-enum-hint)`: Returns `(candidate label annotation)` of the candidate at `index`. The label is shown with the candidate such as `"1"`. |
| `set-candidate-index` | `(set-candidate-index c index)`: Called when a candidate is chosen in the candidate window. |
| `prop` | `(prop c message)`: Called when an action is chosen in a toolbar. `context-prop-activate-handler` uses the actions. See [action.md](action.md). |
| `input-string` | `(input-string c str)`: Called when the application inputs a string. |
| `focus-in` | `(focus-in c)`: Called when the application gets the focus. |
| `focus-out` | `(focus-out c)`: Called when the application loses the focus. |
| `place` | `(place c)`: Called when the input point such as the cursor is moved. |
| `displace` | `(displace c)`: Called when the input at the input point is discontinued. It must not update the preedit. |

## Context

A context keeps the state of an input method for an input field. Its
record extends `context-rec-spec` as `upcase-context-rec-spec` does.
`define-record` defines `upcase-context-new`, `upcase-context-text`,
`upcase-context-set-text!` and so on.

## Keys

A key is a number for a printable character such as `97` for "a", and
a symbol for the others such as `'return`, `'backspace` and `'left`.
`state` has the bits of the modifiers. `shift-key-mask`,
`control-key-mask` and so on test them. See [key.md](key.md) for the
key bindings that users can change.

A key that the input method doesn't consume must be passed to the
application with `(im-commit-raw c)`.

A modifier key alone such as Shift and a keypad key such as `keypad-4`
aren't passed to the key handlers by default. See
`im-receive-modifier-keys!` and `im-receive-keypad-keys!` in
[compatibility.md](compatibility.md).

A key is the character that the key types in the layout that the user
uses. An input method whose layout is defined by the positions of the
keys such as a Hangul layout can get the keys in the "us" layout
instead. See `im-set-keyboard-layout!` in
[compatibility.md](compatibility.md).

## Preedit and commit

`(context-update-preedit c segments)` shows the preedit. `segments` is
a list of `(attribute . string)`. The attribute is `preedit-none`,
`preedit-underline`, `preedit-reverse`, `preedit-cursor` or
`preedit-separator`, and they can be combined with `bitwise-ior`.
`preedit-cursor` puts the cursor at the segment.

`(im-commit c string)` inserts `string` into the application.

## Candidates

The candidate window shows the candidates that `get-candidate`
returns:

| Procedure | Description |
| --- | --- |
| `(im-activate-candidate-selector c n page-size)` | Shows the candidate window with `n` candidates and `page-size` candidates for each page. |
| `(im-select-candidate c index)` | Highlights the candidate at `index`. |
| `(im-shift-page-candidate c forward?)` | Shows the next page if `forward?` is true, and the previous one otherwise. |
| `(im-deactivate-candidate-selector c)` | Hides the candidate window. |

## Tests

`im-driver` drives an input method without an application. See
[test.md](test.md).

## Examples

The input methods in `scm/` are examples. `scm/direct.scm` is the
smallest one. `scm/elatin.scm` uses the candidate window.
