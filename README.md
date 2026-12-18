# rockmacs — Rocket.Chat for Emacs

Lean Rocket.Chat client built on Emacs' native facilities: C JSON parser
(`json-parse-string`/`json-serialize`), `url.el` + GnuTLS, `sqlite`, and
`notifications.el`. Only `websocket` is required. When `treemacs` is installed, it
draws the room list. Requires Emacs 30+.

## Setup

```elisp
(use-package websocket)                 ; the one external dependency

(use-package rockmacs
  :ensure nil                           ; local checkout, not on ELPA
  :load-path "~/dev/rockmacs"
  :defer t
  ;; Commands live in several files; the generated autoloads map each
  ;; one to the right file.  Run `make` once (and after updating): it
  ;; generates them and byte-compiles.
  :init
  (load "rockmacs-autoloads" nil t)
  (keymap-global-set "C-c r" rockmacs-prefix-map)  ; which-key shows the menu
  :custom
  (rockmacs-server "https://chat.example.com"))
```

`~/.authinfo.gpg`:

```
machine chat.example.com login <user-id> password <personal-access-token>
```

Alternatively, use your username (or e-mail) and account password. Two-factor codes are prompted for. If no auth-source entry exists, you are prompted for both values.

`M-x rockmacs-connect` asks for username and password once. The session is then kept in the cache DB (mode 600) like the desktop app does. `M-x rockmacs-logout` forgets it, and `M-x rockmacs-reload` picks up a rebuild. Then `M-x rockmacs-sidebar` / `rockmacs-switch-room` / `rockmacs-direct-message`.

## Global keys (`C-c r` …)

| Key | Action |
|---|---|
| `c` | connect |
| `b` | switch room |
| `s` | show room list |
| `m` | direct message |
| `d` / `l` | disconnect / log out |
| `R` | reload rockmacs |
| `D` | diagnose connection |

## Room buffer keys

| Key | Action |
|---|---|
| `RET` | send (or follow link in the log) |
| `C-j`, `S-RET` | newline in input |
| `M-<` (twice) / `C-c C-o` | load older history |
| `C-c C-e` / `C-c C-g` | edit message at point (or your last) / cancel |
| `C-c C-k` | delete message |
| `C-c C-r` | react (emoji picker) |
| `C-c C-s` | show room list |
| `C-c ?` | show these keys (which-key) |
| `C-c C-t` | open thread |
| `C-c C-a` | upload file |
| `C-y` | yank, or upload the image on the clipboard (a screenshot, say) |
| `C-c C-w` | copy permalink |
| `M-p` / `M-n` | previous / next message |
| `RET` / `mouse-2` / `o` on an image | open full size (`image-mode`) |
| `w` on an image | copy image URL |

## Emoji

- **Reactions:** `C-c C-r` opens a picker that shows each emoji next to its name. The message's current reactions come first (yours are marked, and picking one removes it), then your recently used ones. Keep the recent list across sessions with `(add-to-list 'savehist-additional-variables 'rockmacs-emoji-recent)`.
- **While typing:** `:th…` completes Rocket.Chat shortnames (`:thumbsup:`). With corfu installed, a popup appears automatically (`rockmacs-room-use-corfu`). Times like `12:30` don't trigger it.
- **Names:** the server's custom emoji are included. The standard names come from the JoyPixels emoji-toolkit `emoji.json`; `tools/gen-emoji.py` regenerates `rockmacs-emoji-data.el`.

## Room order

Within each sidebar group, and in `rockmacs-switch-room`, rooms are sorted by latest activity, newest first. A room moves up as soon as a message arrives. Set `(setq rockmacs-room-sort 'name)` to sort alphabetically.

## Avatars

The room list shows avatars: room avatars for channels and groups, and user avatars (with a presence dot) for direct messages. They're cached on disk in `~/.emacs.d/rockmacs-avatars/` and refreshed in the background after a day. Options: `rockmacs-avatars` (nil turns them off), `rockmacs-avatar-size` (default: font height), `rockmacs-avatar-ttl`. `M-x rockmacs-avatar-clear-cache` reloads them all.

## Inline images

Images show inline in graphical Emacs. Set `rockmacs-inline-images` to nil to show `[image: …]` links instead. `rockmacs-image-max-width` and `rockmacs-image-max-height` set the size (default 480×360). Downloaded images are kept in memory up to `rockmacs-image-cache-bytes` (default 32 MiB), oldest dropped first. Session credentials are only sent to your own server, never to external image hosts.

**Pasting images:** with an image on the clipboard (a screenshot, an image copied in a browser), `C-y` in a room shows it in the minibuffer and asks for a description. `RET` uploads it as `Clipboard <date>.png`, `C-g` cancels. If the clipboard also holds text, as when copying spreadsheet cells, `C-y` yanks the text. `M-x yank-media` uploads the image in that case too. This needs graphical Emacs.

## Architecture

| File | Role |
|---|---|
| `rockmacs.el` | customs, account, connect/login |
| `rockmacs-http.el` | async REST (`url-retrieve`, native JSON, 429 retry, multipart) |
| `rockmacs-ddp.el` | realtime DDP websocket: push events only, reconnect with backoff |
| `rockmacs-store.el` | hash-table state + SQLite room-list cache |
| `rockmacs-render.el` | message rendering/markdown/code fontification |
| `rockmacs-room.el` | room & thread buffers |
| `rockmacs-tree.el`, `rockmacs-treemacs.el` | sidebar (treemacs or tabulated-list) |
| `rockmacs-image.el` | inline images: async fetch (4 parallel), cache, blurred previews |
| `rockmacs-avatar.el` | sidebar avatars, memory + disk cache |
| `rockmacs-notify.el` | desktop notifications, mode-line counter |

Version switches: history uses `rooms.history` on server ≥ 8.9 and
`channels/groups/im.history` on older servers. Uploads use `rooms.media` + `rooms.mediaConfirm` on
≥ 6.8 and `rooms.upload` on older servers.

## Development

```
make           # autoloads, compile, test
make autoloads # regenerate rockmacs-autoloads.el
make compile   # byte-compile, warnings are errors
make native    # native-compile
make test      # ERT, offline
make clean     # remove build output
```

Build output (`*.elc`, `rockmacs-autoloads.el`) is not tracked.
