## Key-bindings

uim has a key-binding method called 'define-key'. You can use
define-key in ~/.uim to customize key-bindings. As rough
explanation, there are some basic rules.

1. it accepts single ascii char

   ```scheme
   (define-key anthy-kana-toggle-key? "q")
   ```

2. single ascii char is case sensitive

   ```scheme
   (define-key anthy-commit-as-opposite-kana-key? "Q")
   ```

3. it also accepts keysyms (see uim-key.c for now)

   ```scheme
   (define-key generic-beginning-of-preedit-key? "home")
   ```

4. it also accepts previously defined key

   ```scheme
   (define-key anthy-delete-key? 'generic-delete-key?)
   ```

5. keys can be modified

   ```scheme
   (define-key my-delete-key? "<Control>d")
   (define-key reset-key? "<Control><Alt>delete")
   ```

6. \<Shift> modifier is implied for single ascii char appropriately

   ```scheme
   (define-key foo-key? "<Control>A")  ;actually Control + Shift + a
   (define-key foo2-key? "<Control>a") ;actually Control + a
   (define-key bar-key? "<Alt>%")      ;actually Alt + Shift + 5
   (define-key baz-key? "<Shift>home") ;non-ascii keys need explicit shift
   ```

7. keys can be or'ed

   ```scheme
   (define-key anthy-hankaku-kana-key? '("<Control>q" "<Control>Q"))
   (define-key anthy-on-key? '("<Control>j" "<Control>J" generic-on-key?))
   ```

8. a modifier key alone can be a key. Shift_key, Control_key,
   Alt_key, Meta_key, Super_key and Hyper_key match both of the
   left one and the right one. Shift_L_key and so on match only the
   left one, and Shift_R_key and so on match only the right one

   ```scheme
   (define-key switch-im-key? "<Control>Shift_key")
   (define-key my-switch-im-key? "<Control>Shift_R_key") ;only Right Shift
   ```

   The side is known only with a bridge that tells it: the GTK 3,
   GTK 4, Qt 5 and Qt 6 immodules, uim-xim, uim-wayland and
   ibus-engine-uim. The others such as the TQt immodule pass a
   modifier key without a side, which Shift_L_key and Shift_R_key
   don't match.

And some advanced rules.

9. it also accepts define-time dereference rather than runtime dereference

   ```scheme
   (define-key my-on-key? generic-on-key?)
   ;after now, redefinition of generic-on-key? not affects my-on-key?

   ;overriding preexisting definition
   (define-key generic-on-key? (list "<Alt>`" generic-on-key?))

   ;bad definition: causes infinite loop
   (define-key generic-on-key? (list "<Alt>`" 'generic-on-key?))
   ```

10. it also accepts emacs-like syntax

    ```scheme
    (define-key my-delete-key? "C-d")
    (define-key reset-key? "C-A-delete")
    (define-key baz-key? "S-home")
    (define-key anthy-on-key? '("C-j" "C-J" generic-on-key?))
    ```

## Customization guide

You can customize key-bindings with uim-pref such as uim-pref-gtk3
and uim-pref-qt6. A key-binding in uim-pref is a custom variable of
the key type such as `generic-on-key`, which defines the key
predicate `generic-on-key?`. `uim-custom-cli --list` lists them, and
`uim-custom-cli` sets them. See [uim-custom-cli.md](uim-custom-cli.md).

```console
$ uim-custom-cli --save generic-on-key '("<Control>j" "zenkaku-hankaku")'
```

You can also use define-key in ~/.uim. It overrides the
settings by uim-pref. See [dot-uim.md](dot-uim.md).

```scheme
(define-key generic-on-key? '("<Control>j" "zenkaku-hankaku"))
```

## FAQ

Q. "\<Control>a" does not catch 'Control + Alt + a'. Is this a bug?

A. No. uim does exact match. Following 2 definitions are
distinguished.

```scheme
(define-key foo-key? "<Control>a")
(define-key bar-key? "<Control><Alt>a")
```
