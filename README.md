# cool-ai

Claude in Emacs: a place to work with it, in place of the terminal.

**This is ALPHA software. Things will change and it may be unstable.**

**Right now only Claude is supported. Other AI backends will be added in the
future.**

`M-x cool-ai` starts a session with Claude in a buffer of its own. The `claude`
command of Claude Code runs behind it, so what that can do works here too:
Claude reads and changes files, runs commands, makes plans, and asks before it
does something. And there is more. Claude knows where you are in Emacs, can look
things up in it, and can run Lisp in it if you allow that.

```
 ┃ You                                        copy  edit  rewind  fork  12:19
 ┃ Why is (twice 4) 12?
 ┃ ▸ math.el:4
 │
 ● Read math.el                                                       5 lines
 │
 ● Edit math.el                                                         +1 −1
 │ 5 − (* x 3)
 │ 5 + (* x 2)
 │
 │ twice multiplied by 3. Now it does by 2, so (twice 4) is 8.
 └ 2 steps · math.el +1 −1 · 6.1s · 120 tokens          review  copy  again


   ◉ math.el:4  + file                                              Ask first
 ┃ Go on
```

From any other buffer, Claude can change the code at point, explain or review
it, write the message for a commit, and suggest how to go on while you type.

## What it needs

- Emacs 31.1
- The `claude` command, and an account for it. The
  [documentation of Claude Code](https://code.claude.com/docs) says how to
  install it, and `M-x cool-ai-login` logs in.

It needs no other packages. It works in a terminal too; to click on things
there, turn on `xterm-mouse-mode`.

## Installing

`/path/to/cool-ai` stands for the folder that this file is in. To install it as
a package, evaluate this once:

```elisp
(package-install-file "/path/to/cool-ai")
```

Emacs loads it when you first use it then. To update it, do the same again.

Or use it right from its folder, with this in your init file:

```elisp
(add-to-list 'load-path "/path/to/cool-ai")
(require 'cool-ai)
```

No key is bound outside of its own buffers. This puts its commands on `C-c a`:

```elisp
(keymap-global-set "C-c a" 'cool-ai-map)
```

## A session

`M-x cool-ai` starts one in the root of the project that you are in, and
`C-u M-x cool-ai` asks for the directory. Write at the bottom what you want, and
press `RET`. You can write on while Claude works; what you send then waits until
it is its turn.

| Key                     |                                                    |
|-------------------------|----------------------------------------------------|
| `RET`                   | Send it                                            |
| `C-j`, `S-RET`, `M-RET` | A new line                                         |
| `C-RET`                 | Stop what runs, and send it now                    |
| `/`                     | A menu with all commands                           |
| `@`                     | Mention a file or buffer                           |
| `!`                     | Run a command in a shell; Claude sees what it says |
| `M-p`, `M-n`, `M-r`     | What you wrote before                              |
| `TAB`                   | Show or hide what is below a line                  |
| `S-TAB`                 | What Claude may do without asking                  |
| `C-c C-c`               | Stop Claude                                        |
| `C-c C-o`               | What Claude edited                                 |
| `C-c C-s`               | All settings of the session                        |
| `C-c ?`                 | Help, with all other keys and commands             |

Most terminals can’t send `C-RET`. The words and signs in a session can be
clicked, and the right mouse button shows what can be done with what is there.
Pictures can be pasted or dropped into a message.

### What Claude may do

Claude reads the files in its directory without asking, and runs commands that
only look, like `ls`. Before it changes a file or runs any other command, a card
in the session asks you. `y` says yes and `n` says no; or write what it should
do instead. With `e` you change the command or the text first. Other buttons
allow such a thing for good.

`S-TAB` goes from asking first to editing freely, planning first, and letting
Claude work on its own. `M-x cool-ai-rules` shows the rules about what is always
allowed and what never is.

`C-c C-o` shows what Claude edited, and each of these changes can be taken back.
What a command in the shell changed isn’t a part of that.

### Conversations

- `C-c C-b` goes back to before one of your messages, and takes back what Claude
  edited since, if you want.
- `C-c C-f` goes on in a second session, and leaves the first as it is.
- `C-c C-l` starts a new conversation.
- `M-x cool-ai-continue` goes on with the last conversation in this directory.
- `M-x cool-ai-sessions` shows all of them, with those you had in the terminal.

### Fewer tokens

Claude reads the whole conversation again at each step, so a long one uses up a
plan quickly. Two options keep that small:

- `cool-ai-memory`: when a conversation gets longer than this many tokens,
  Claude sums up its older part.
- `cool-ai-gist`: after a break Claude goes on with a gist of the conversation,
  which Emacs makes. A sign above the composer says so, and a click on it
  changes it.

Nothing is lost by either, as Claude can look up in Emacs what was said and
done. `M-x cool-ai-usage` shows how full a conversation is, and how much of your
plan is used.

## From any buffer

These are the commands in `cool-ai-map`, here with `C-c a` in front:

| Key         | Command            |                                           |
|-------------|--------------------|-------------------------------------------|
| `C-c a a`   | `cool-ai`          | Start a session                           |
| `C-c a SPC` | `cool-ai-ask`      | Ask something, about where you are        |
| `C-c a .`   | `cool-ai-do`       | Choose what to do with what is here       |
| `C-c a e`   | `cool-ai-edit`     | Change what is here, as you say           |
| `C-c a x`   | `cool-ai-explain`  | Explain it                                |
| `C-c a f`   | `cool-ai-fix`      | Fix the errors here                       |
| `C-c a d`   | `cool-ai-document` | Write its documentation                   |
| `C-c a t`   | `cool-ai-test`     | Write tests for it                        |
| `C-c a v`   | `cool-ai-review`   | Look for mistakes in what isn’t committed |
| `C-c a m`   | `cool-ai-commit`   | Write the message for a commit            |
| `C-c a TAB` | `cool-ai-cocreate` | Suggest how to go on at point             |
| `C-c a y`   | `cool-ai-yes`      | Say yes to what Claude asks               |
| `C-c a n`   | `cool-ai-no`       | Say no to it                              |
| `C-c a s`   | `cool-ai-switch`   | Go to the last session                    |

`C-c a ?` shows the others.

What `cool-ai-edit` and `cool-ai-document` write shows in place, but isn’t real
yet: `y` takes it, `n` leaves it, `a` says more about it, and `c` compares it.
They are about the selected text, or the definition or paragraph at point.

### Writing along

With `M-x cool-ai-cocreate-mode` Claude suggests how to go on whenever you
pause, in gray after point. `TAB` takes it, `M-f` takes a word of it, `M-n`
shows another one, and `C-g` sends it away. `M-x cool-ai-global-cocreate-mode`
does that in all buffers with code or text. The quickest model writes these, but
each of them takes tokens.

### The right mouse button

This adds what Claude can do to the menu of the right mouse button:

```elisp
(context-menu-mode 1)
(add-hook 'context-menu-functions #'cool-ai-context-menu)
```

## What Claude sees of Emacs

What Claude sees goes to Anthropic, so this is good to know:

- With each message goes where you are: the lines around point, the selected
  text, and the errors that Emacs found there. The option is `cool-ai-context`,
  and `C-c C-v` changes it in a session.
- At the start of a session Claude is told how your Emacs is set up. The option
  is `cool-ai-tell-setup`.
- Claude can look at Emacs without asking: at any buffer, at documentation, keys
  and messages, and at a picture of the frame. With `cool-ai-emacs-info` you can
  have it ask, or never do it.
- Claude asks before it runs Lisp in Emacs. The option is `cool-ai-emacs-code`.
- Files and buffers that match `cool-ai-emacs-private`, like those with
  passwords and keys, never go along, and Claude has to ask each time to look at
  them.

These options are about Emacs. What Claude does with files and in a shell is up
to the mode and the rules of the session. `C-c C-k` locks all of it down: Claude
may only do what a rule allows then, and nothing in Emacs.

## Options

`M-x customize-group RET cool-ai RET` shows all of them. Some to begin with:

| Option                   |                                                  |
|--------------------------|--------------------------------------------------|
| `cool-ai-program`        | The `claude` command, if Emacs doesn’t find it   |
| `cool-ai-default-model`  | The model of new sessions, like `"sonnet"`       |
| `cool-ai-default-effort` | How hard it thinks, from `"low"` to `"max"`      |
| `cool-ai-default-mode`   | What Claude may do without asking, like `"plan"` |
| `cool-ai-instructions`   | What else to tell Claude in each session         |
| `cool-ai-display-action` | Where the buffer of a session shows              |
| `cool-ai-act-model`      | The model that changes text in place             |
| `cool-ai-cocreate-model` | The model that writes along                      |
| `cool-ai-cocreate-modes` | Where Claude writes along in all buffers         |

In the settings of a session (`C-c C-s`), `keep` makes a choice that of all new
sessions.

## In Lisp

```elisp
;; These wait for the answer.
(cool-ai-query "What rhymes with orange?")
(cool-ai-y-n "Is a tomato a fruit?")            ; "y" or "n"
(cool-ai-eff 0.7 "Why is the sky blue?")        ; 0 is the cheapest, 1 the best

;; This doesn’t.
(let ((buffer (current-buffer)))
  (cool-ai-later "Write a haiku about Lisp."
                 (lambda (answer)
                   (with-current-buffer buffer (insert answer)))))
```

`cool-ai-session-hook` runs in each new session, and `cool-ai-turn-hook` each
time that Claude is done in one.

## When something goes wrong

`M-x cool-ai-log` shows from then on all that Emacs and `claude` say to each
other. Your conversation is a part of that, so read it before you give it to
others.

## Files

| Folder     |                                                                |
|------------|----------------------------------------------------------------|
| `core/`    | The link to the `claude` command, and asking it from Lisp      |
| `display/` | How it looks: colors, Markdown, steps, and conversations       |
| `emacs/`   | What Claude knows of Emacs, and does in it                     |
| `session/` | Sessions: messages, cards, commands, panels, old conversations |
| `editing/` | Changing text in place, and writing along                      |
| `test/`    | The tests                                                      |

`cool-ai.el` brings it all together. `test/run.sh` compiles a copy of the
package and runs the tests, for which it needs neither an account nor the
network. `test/run.sh dock` runs only those with “dock” in their name.

## License

This work is in the public domain. Where the law doesn’t have that, it is
licensed under the Creative Commons Zero (CC0). It comes without any warranty.
