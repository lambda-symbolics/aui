# AUI

Use AUI to open your [Autolith](https://github.com/lambda-symbolics/autolith)
channels in a native window on Linux, macOS or NetBSD.

![A conversation in AUI](assets/pictures/conversation.png)

## Install

You need Autolith with the [native channel protocol](https://github.com/lambda-symbolics/autolith/blob/627e43c0c5b7f7cabb054b9c1518b6ffdd2c8071/docs/client-protocol.org) from commit `627e43c0`,
FLTK 1.4 and a C++17 compiler. Use Lightfast with `window-focused-p` and,
on macOS, `set-dock-badge` (commit `ce371391` or later). Autolith v0.76.0 and
earlier releases predate the native service.

| System | Packages |
|---|---|
| macOS | `brew install fltk` |
| Arch | `pacman -S fltk glib2` |
| NetBSD | from pkgsrc: `x11/fltk`, `devel/gmake`, `shells/bash`, `devel/pkgconf` |

Install the [Autolith build prerequisites](https://github.com/lambda-symbolics/autolith/blob/627e43c0c5b7f7cabb054b9c1518b6ffdd2c8071/docs/clanker-guide.org#source-checkout)
before you build from source.

```sh
git clone https://github.com/lambda-symbolics/autolith.git
cd autolith
git checkout 627e43c0c5b7f7cabb054b9c1518b6ffdd2c8071
script/bootstrap
export AUI_AUTOLITH_ROOT=$PWD
bin/autolith auth        # sign in to a model provider (once)
cd ..

git clone https://github.com/lambda-symbolics/lightfast.git
git clone https://github.com/lambda-symbolics/aui.git
cd aui && script/install
```

In your shell profile, put the `bin` directory of the Autolith checkout and
`~/.local/bin` at the front of your `PATH`. Run `aui` or `unslop`. On macOS
you can also open Autolith from `~/Applications`. Allow time for a rebuild
the first time you run `aui` after an update.

For release builds, follow [Stage a Unix release](docs/packaging.md).

If you installed a packaged release, choose **Update** above the composer
when a newer version is available. Send or clear your drafts first. Confirm
**Update and restart AUI** to install the release and build the recovery and
active images. Work stops in all channels before you return to your channel
on the new server. For Nix installations, update your flake or profile.

## Run

```sh
aui                     # open the latest channel for this directory, or a new one
aui open                # pick a channel
aui open ID             # open the channel with this ID
aui -C ~/work/project   # start as if in that directory
```

Use the usual Autolith options. Commands such as `aui auth` run in the terminal.

The number in the window title is the total of unread messages in top-level
chats, including folded chats. If you minimize the window or switch to another
application, new messages in the current chat count as unread until you return.

You can also see the count on the macOS Dock or on Linux launchers that
support Unity badges. On Linux, run `script/install` to install `aui.desktop`.
You need GLib and a session bus. On GNOME without a compatible dock, open
the notification list in the top bar to see the count.

To start AUI from Autolith, run `autolith client -- aui --client`.
Use `--client` to read the private endpoint from standard input.

Choose **Use dark theme** from the channel menu (`…`) to switch colors. Choose
**Use light theme** to switch back. The choice is saved between runs. Light is
the default theme.

Use **+** beside the composer to attach files. With a server that supports file
uploads, you can send Markdown and other files for the agent to read. A copy is
stored on the server. With older servers, you can attach images.

## Keys

| Key | Action |
|---|---|
| Enter | send, or steer the agent while it works |
| Tab | queue a follow-up while the agent works |
| Escape | stop the agent |
| `(` | type a command or a Lisp form, as in the terminal |
| `@` | mention someone |
| 1 to 9 | answer an approval |
| Ctrl+K | open the commands |
| Ctrl+, | open the settings |
| Ctrl+S | show or hide the channel list |
| Ctrl+O | find a channel |
| Ctrl+N | start a new channel |

On macOS, use Command instead of Ctrl.

## Unslop

Run `unslop DIRECTORY` to edit comments, strings and docstrings in Common Lisp
source files. Changes are saved in place when you pause typing. Review the diff
before you commit.

## Develop

The three interface exercises need a display, even when the window is hidden.
```sh
script/check            # run the tests and the source checks
script/exercise         # drive the demonstration offscreen
script/exercise-live    # drive real turns against a scripted model (no account needed)
script/exercise-unslop  # edit files in a temporary checkout
script/run --demo --size 1400x900 --shot /tmp/aui.png
```

Read [AGENTS.md](AGENTS.md) before you change AUI.

## License

AUI and Unslop are licensed under COLL-Attribution. See [LICENSE.lisp](LICENSE.lisp) for the terms.
