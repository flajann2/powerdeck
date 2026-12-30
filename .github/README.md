# PowerDeck

[![](https://github.com/flajann2/powerdeck/actions/workflows/build.yml/badge.svg)](https://github.com/flajann2/powerdeck/actions/workflows/build.yml) [![](https://img.shields.io/badge/license-MIT-blue.svg)](https://github.com/flajann2/powerdeck/blob/master/LICENSE)

![](/docs/images/window.png)

## Created By

Fred Mitchell

## Introduction

PowerDeck is a driver and application for Elgato's Stream Deck for Linux, written in Haskell.

Streamdeck is a capable device, yet Elgato simply does not support Linux, as of the time of this writing. There is a Python version of the same available, but limited in its capabilities.

I wish to strike out in a new direction for supporting Streamdeck, to be more on a par with some of the functionality available for it under Windows, at least, and beyond.

## Features

### On the deck

- **Animated keys**: WebP and GIF play on the keys, on several at once. If USB cannot keep up, frames are dropped rather than the timing.
- **Pictures of most kinds**: SVG, PNG, JPEG, WebP, GIF, BMP, TIFF and TGA, scaled to fit, with any background colour.
- **Labels** in any installed font, size and colour, in fifteen positions, with an outline that keeps them readable over a picture.
- **Pages**, as many as you like, each with a name, and keys that lead to them.
- **States**: a key can have several, each with its own look and actions, such as a microphone switch that turns red. "Switch to" says which comes next.
- **Commands**: a key runs any program, and leaves it running on its own. For shell things such as pipes, use `sh -c '…'` or `fish -c "…"`.
- **Keystrokes and text**: a key presses keys, one or a whole series, or types text, in whichever application has the focus. The characters are right on any keyboard layout. Hold the key, and it repeats as on a keyboard.
- **Made for games too**: they get the key codes that a keyboard sends, within a few milliseconds, and see a key held for as long as you hold it. See "Games" below.
- **A page for each application**: it comes forward when that application gets the focus, and makes way again when it loses it. See "Keystrokes, and pages for applications" below.
- **Brightness** from a key or the window, and dimming when you are away, or at once from the icon in the status bar. A key press wakes the deck.

### In the window

- Shows the deck as it is, animations included. Turn a page on either and the other follows. Changes appear on the deck as you type.
- **Copy and paste keys**, to any page or deck, with their picture, label, actions and every state: Ctrl+C and Ctrl+V, or the buttons beside the deck. Pasting replaces what was there, and Undo brings it back.
- Drag a key onto another to swap them. Drop a picture file on a key.
- **Record** keystrokes by pressing them, or the exact keys, for games.
- Choose the application a page belongs to from those you have open, on every workspace.
- **Import and Export** all pages, with their pictures if you like, in the Deck menu. You see what imported keys can do before they are in, and can add them to your own pages. See "Sharing pages" below.
- Undo, for everything.
- "Try It" does what a key does, without a deck. All but keystrokes and text: those would go to PowerDeck itself, which has the focus then.

### Behind it

- **Runs in the background**: close the window and the deck carries on. An icon in the status bar brings it back, lit while a deck is connected. It works in any bar with a StatusNotifierItem tray: Waybar, KDE, Xfce and most others.
- **Starts when you log in**, if you switch that on in the Deck menu.
- **Unplug and replug** the deck whenever you like.
- **Takes over from streamdeck-ui**: your pages come across, and changes are kept in step both ways, so you can go back. See below.
- **Quick to start**: animated keys are there almost at once. Only the first time does each have to be scaled. The results are kept in `~/.cache/powerdeck`, about 500 MB at most, and you can delete that at any time.
- **Notices changed pictures**: save over an icon, and its keys show the new one within a few seconds.
- **Settings you can read**: one JSON file, saved as you go.
- **Plugins**: other programs, in any language, can follow the keys and change what is on show. In the AUR packages, or when you build it yourself: see Plugins below.
- **Pages from other programs**: a program can send PowerDeck pages of its own, with their keys and pictures, and act on them when they are pressed. See "Pages from a program" below.
- `powerdeck`, for the terminal: `run`, `pages`, `play`, `list`, `doctor` and `inspect`.

### Not yet

- Animated PNG, which shows as a still.
- The rest of the plan, under Architecture below.

## Decks

| Deck           | Keys | Also                     | Tried on a real one |
|----------------|------|--------------------------|---------------------|
| Original V2    | 15   |                          | yes                 |
| Original, MK.2 | 15   |                          |                     |
| Mini           | 6    |                          |                     |
| XL             | 32   |                          |                     |
| Neo            | 8    | not its info screen      |                     |
| \+             | 8    | no actions for dials yet |                     |
| Pedal          | 3    |                          |                     |

What is sent to each is tested against what the Python library sends. Studio and

- XL are not supported yet.

## Installing

### On Arch, from the AUR

`powerdeck` builds it from source, and `powerdeck-bin` installs it already built.

```
aura -A powerdeck             # or: aura -A powerdeck-bin
systemctl --user enable --now powerdeck.service
```

The second line starts it now, and in the background each time you log in. "Start when I log in", in the Deck menu, does that too, and turns either off. If your session does not tell systemd when it starts, have your compositor start it instead. In Hyprland: `exec-once = systemctl --user start powerdeck`

Both packages bring hidapi with them, and the udev rule that lets you open the deck without root. If the deck was plugged in before you installed, unplug it and plug it back in once.

Keys that send keystrokes need nothing more on Hyprland, Sway and KDE, except that on the first two `wtype` is for typing what is not on your keyboard layout. X11 does need more.

```
aura -S wtype                 # Hyprland, Sway: for characters you have no key for
aura -S xdotool xorg-xprop    # X11
```

Only one program can use a deck at a time, so quit streamdeck-ui first, and stop it from starting by itself.

### On Debian, Ubuntu, Fedora and openSUSE

Download the `.deb` (Debian 13, Ubuntu 24.04, or later) or the `.rpm` (Fedora, openSUSE Tumbleweed) from the [latest release](https://github.com/flajann2/powerdeck/releases/latest), and open it with your software installer. Or in a terminal:

```
sudo apt install ./powerdeck_*_amd64.deb       # Debian, Ubuntu
sudo dnf install ./powerdeck-*.x86_64.rpm      # Fedora
```

Then start PowerDeck from your launcher. Everything it needs comes with it, the udev rule included. To have it start when you log in, open the Deck menu and switch on "Start when I log in".

### From source

It needs GHC 9.2 or later, cabal, GTK 4.12 or later, hidapi, libwebp, Pango and librsvg. On Arch, `make deps` gets all but GHC, and `wtype` for keystrokes.

```
git clone https://github.com/flajann2/powerdeck
cd powerdeck
make install        # again after each update; make uninstall undoes it
```

This puts PowerDeck in `~/.local/bin` and in your launcher, and has systemd start it in the background when you log in. If your session does not tell systemd when it starts, it says so, and what to do instead.

Your deck may also need a udev rule, which `make install` does not add: see below.

Only one program can use a deck at a time, so quit streamdeck-ui first, and stop it from starting by itself.

### If the deck cannot be opened

Quit any other Stream Deck program first: only one can use a deck at a time.

Otherwise your system is probably missing the udev rule that lets you open a deck without root. The AUR, `.deb` and `.rpm` packages install it. Built from source, you have to add it yourself, unless streamdeck-ui already works for you. The same goes for any Flatpak, because a Flatpak cannot install udev rules. This works in any shell, from any directory:

```
printf '%s\n' 'SUBSYSTEM=="usb", ATTRS{idVendor}=="0fd9", TAG+="uaccess"' 'KERNEL=="hidraw*", ATTRS{idVendor}=="0fd9", TAG+="uaccess"' | sudo tee /etc/udev/rules.d/70-powerdeck.rules
sudo udevadm control --reload-rules && sudo udevadm trigger
```

Then unplug the deck and plug it back in. The rule is also in `packaging/70-powerdeck.rules`.

## Using it

```
make run                      # the window
make run PLUGINS=1            # the window, taking plugins
make background               # only the icon
make pages                    # every page, as text
make pages ARGS="--pictures ~/pages"
make doctor                   # when the deck does not respond
make test                     # the tests; LATENCY=0 leaves out timing key presses
```

`make help` lists the rest. In the terminal alone, `powerdeck run` puts your pages on the deck: Enter shows the next one, and a number shows that page.

To stop PowerDeck, use Quit in the icon's menu or in the window's Deck menu.

If `doctor` says the deck refuses messages, unplug it and plug it back in. Decks get stuck like that when a program using them is killed outright.

## Keystrokes, and pages for applications

### Keystrokes

Click Record, press the keys, and click Stop. Or write them, as in streamdeck-ui:

| Written                | Means                                                    |
|------------------------|----------------------------------------------------------|
| `ctrl+shift+t`         | held together                                            |
| `ctrl+k,ctrl+c`        | one after the other                                      |
| `a,delay 2,b`          | with two seconds between; `delay` alone is half a second |
| `plus`, `comma`        | those two keys                                           |
| `enter`, `pageup`      | keys by name, as are `esc`, `f5`, `left` and `volumeup`  |
| `calc`, `mail`, `undo` | keys only some keyboards have                            |
| `super`                | a modifier pressed by itself                             |
| `key_q`                | the key where a US keyboard has its Q, whatever is on it |

Keys stay down for as long as you hold the key on the deck, so they repeat as on a keyboard. That goes for one key, or several held together. Those that come one after the other are sent once.

"Type text" is for whole phrases. It is typed as it is, line breaks included. It is also saved as it is, readable, so it is no place for a password.

While recording, PowerDeck asks the desktop to leave its own shortcuts alone. If it does not, write those by hand.

### Games

Most games go by which key is pressed, not by what is on it. PowerDeck presses the same key that your keyboard has for it, so recording as usual will do for most. It has been tried with Path of Exile 2, on Hyprland.

Hold a key on the deck, and the game sees it held. You can hold several at once, such as one skill while you press another. If the deck is unplugged meanwhile, they are let go.

Give the game a page of its own, as below, and it is there when the game starts.

If you use several keyboard layouts, switch on "Record exact keys, for games", under the keystrokes. Then it writes down the place of each key, such as `key_q`, and always presses that one. The switch stays as you leave it, for every key on the deck.

Key presses arrive within a few milliseconds. The tests see to that.

Many online games have rules about this. Path of Exile, for one, is widely understood to allow one action for each press, so do not put several on one key without looking that up.

### Pages for applications

Name a page after an application, or choose the application under the page's name. Choosing also names the page after it. You can then call the page anything you like: what you chose counts, not the name.

Every application with a window open is there to choose, whichever workspace or virtual desktop it is on. Each can have one page.

Games from Steam that run with Proton only say a number, such as `steam_app_2694490`. PowerDeck shows what they are called instead, from the files Steam keeps for each game that is installed. The number is what it saves, so the page works on other computers too.

When it gets the focus, its page comes forward, on the deck and in the window. When it loses the focus, the page from before comes back, unless you have turned the page meanwhile. Going to the PowerDeck window leaves the page as it is, so that you can change it.

A website installed as an app, from Brave or Chrome, is an application of its own, with a name such as `brave-claude.ai__-Default`. The browser's page does not come forward for it, though if you had turned to that page yourself, it stays. You can give the site a page of its own.

### Where this works

| Desktop         | Keystrokes with | Focus from |
|-----------------|-----------------|------------|
| Hyprland        | Hyprland itself | Hyprland   |
| Sway            | Sway itself     | `swaymsg`  |
| KDE, on Wayland | KDE itself      | KDE itself |
| X11             | `xdotool`       | `xprop`    |

`xdotool` and `xprop` have to be installed, and `wtype` on Hyprland and Sway for characters that your keyboard layouts do not have. The `.deb` and `.rpm` normally bring them along. None of it needs a udev rule or special rights.

- Unless you record exact keys, they are sent by what they give, not by where they are, so it does not matter which keyboard layout you have switched to. An older KDE, such as 5.27, is the exception: there it is always the first layout, and what that lacks cannot be typed.
- KDE may let only an installed PowerDeck do this, because it goes by the launcher entry. The window does it there, `powerdeck run` may not.
- GNOME on Wayland offers neither, and the Flatpak cannot do it in KDE.

## Sharing pages

All in the Deck menu, for another computer or for other people:

| Button               | Makes                                                          |
|----------------------|----------------------------------------------------------------|
| Export with Pictures | a `.powerdeck` file: every page of every deck, and all icons   |
| Export This Page     | the same with only the page on show, such as for one game      |
| Export               | a `.json` file with the pages alone, and where their icons are |
| Import               | takes either, and files exported by streamdeck-ui              |

**Only import pages if you trust where they come from.** Their keys can run any command, as you. So before anything is imported, PowerDeck shows every command they can run, every text they can type and every key they can press, also in states that are not on show. Hidden characters are made visible. If there is anything you do not understand, do not import it.

Before you give yours to anyone, look them over too: your commands and texts are in there as they are.

A page exported by itself does not say which deck it is from. Its keys that led to your other pages no longer lead anywhere in the file.

You then choose what becomes of the pages you have:

- **Add to My Pages** puts the new ones after yours, which stay as they are. Pages without any keys are left out. A name you already have gets a number, as in "Music (2)". If you have a page for the same application, yours is still the one that comes forward.
- **Replace My Pages** puts them in place of those you have for the same deck.

You can remove any page afterwards, yours or new. The others keep their numbers, so keys still lead where they did. A key that led to a page you removed says that it is missing, and no later page gets that number while a key still leads there.

Undo brings back what the deck on show had. Before either, all your pages are also put aside in `settings.before-import.json`, next to PowerDeck's settings.

- Each deck gets the pages made for it. If you have none of those decks, added pages go to the one on show. So do those that replace yours, if they are for one deck only.
- Icons go in a folder of their own in `~/.local/share/powerdeck/icons`. Nothing there is ever replaced.
- Fonts are not in the file. If one is missing, the default is used.

## Coming from streamdeck-ui

PowerDeck starts with the pages in `~/.streamdeck_ui.json`, from streamdeck-ui or streamdeck-linux-gui. Its own settings are in `~/.config/powerdeck/settings.json`, but changes are worked into the old file too, so you can go back and forth.

- It takes over only the file of this computer by itself. For one that streamdeck-ui exported, use Import: see "Sharing pages" above.
- Only what you changed is changed there, and the file as it was is kept, with `.before-powerdeck` on the end.
- What the old program changes is taken over when PowerDeck next starts.
- Use one at a time. If both change the file at once, PowerDeck's version wins and the other is kept with `.conflict` on the end.
- The old program has no page names, and no pages for applications, so those are in PowerDeck's file only.

## Plugins

Other programs can take part. They connect over ZeroMQ, with PowerDeck as the router and each plugin a dealer, using [Postillon](https://hackage.haskell.org/package/postillon).

### Trying it

The AUR packages take plugins, from the version after 0.1.0.1. The `.deb`, `.rpm` and Flatpak do not yet. From Hackage, install it with `-fplugins`.

From source it needs GHC 9.4 or later and the ZeroMQ library (`aura -S zeromq` on Arch). Quit PowerDeck if it is running, then:

```
make run PLUGINS=1            # the window, with plugins
make example-plugin           # in another terminal
```

To install it that way, use `make install PLUGINS=1`, each time you install.

Press a key, and the example says so. Type the number of a page, and the deck shows it. There is one in Python too, which does the same:

```
aura -S --needed python-pyzmq python-cbor2
python examples/plugin.py
```

Both are good places to start your own: `examples/Plugin.hs` and `examples/plugin.py`. With cabal alone, add `--project-file=cabal.plugins.project` to each command, or plugins are left out.

### What can be said

| From      | Message     | With                              |
|-----------|-------------|-----------------------------------|
| PowerDeck | `Pressed`   | deck, page number, page name, key |
| PowerDeck | `Released`  | the same as when it was pressed   |
| A plugin  | `ShowPage`  | deck, page number                 |
| A plugin  | `ShowState` | deck, page number, key, state     |

- Every plugin hears of every key.
- A deck goes by its serial number. In what a plugin asks for, an empty one means every deck.
- Keys count from 0 at the top left, so Key 1 in the window is 0 here. Pages and states count from 1, as they do there.
- Each press gets its release, even if the page has changed since, or the deck is unplugged with a key held down. A press that only wakes a dimmed deck is not sent.
- A state chosen by a plugin is saved, as if the key had been pressed.
- Plugins cannot run commands.

A plugin first says `Hello`, and again if PowerDeck has been restarted, and needs a name that no other plugin uses. Each message is a few ZeroMQ frames: `HELLO` or `ACK` alone, or `DATA`, a sequence number and one of the above, those two in CBOR. The details are in `src/PowerDeck/Plugins/Message.hs`, and may still change.

### Pages from a program

A plugin can also bring pages of its own. Then it is a client: it describes its keys, how they look and what each of them should tell it, and PowerDeck does the rest. You need not set up anything. [Music](https://github.com/flajann2/music) does this: its scores and a keyboard to play on appear on the deck when you start it.

- While the client is away, its keys are grey and do nothing. When it comes back they work again at once, and nothing has to be sent again, even if PowerDeck or the computer has been restarted meanwhile.
- Keys that only lead to another page keep working, so you are never stuck on a grey one.
- The pages are in your list like any other. You can change them, and copy their keys to your own pages, where they still reach the client. When the client sends a new design, that replaces your changes on its pages, but not the copies.
- If you remove its page, it comes back the next time the client connects.
- A client cannot run commands or press keys on your computer through PowerDeck. All its keys can do is tell it that they were pressed, turn pages and switch states.
- A press reaches the client in about a millisecond, before anything is drawn.
- streamdeck-ui's file does not get these pages.

1.  For every size of deck

    A client can fit its pages to the decks there are, and should. PowerDeck tells it the serial number, columns, rows and pixels along a key of each one, when it connects and again whenever a deck is plugged in, unplugged or changed for another.

    - Work out places from the columns and rows: the key in a column and row, both from 0, is row × columns + column. Do not count on 15 keys.
    - Give each page the serial number of the deck it is laid out for. A page for no deck in particular goes on all of them. Keys that a deck does not have are not shown.
    - Make the design from what you are told each time, and the mark from the design. When another deck changes the design, the mark differs, and PowerDeck asks for the new pages by itself.
    - A deck that is not connected is listed too, marked as such. Its size may be a guess from its pages, so expect it to change when the deck comes back.
    - Text sizes are in pixels, and keys have between 72 and 120, so let the text grow with them.
    - A deck that PowerDeck has not seen before may start with a copy of the pages of the one it knew, yours included. You are told of it like any other.

    Music does all this: its keyboard is an octave on 15 keys, and a piano of two on an XL.

2.  In Haskell

    `PowerDeck.Plugins.Client` looks after the connection, so that this is a whole client:

    ``` haskell
    {-# LANGUAGE OverloadedStrings #-}
    import Control.Concurrent (threadDelay)
    import Control.Monad (forever)
    import PowerDeck.Plugins.Client

    main :: IO ()
    main = withClient "lamp" design heard (\_ -> forever (threadDelay 1000000))
      where
        design _decks = pure (Design [Sheet "" "main" "Lamp" [on, off]] [])
        on  = pad 0 "on"  (padFace "On")  { padPaper = "#14532d" }
        off = pad 1 "off" (padFace "Off") { padPaper = "#7f1d1d" }
        heard (KeyDown command _) = putStrLn ("Lamp " <> show command)
        heard _ = pure ()
    ```

    `design` is given the decks, see above, and is asked again when they change. `redesign` sends new pages if they have changed, `showSheet` brings one to the front, and `showFace` switches the state of a key.

3.  In any other language

    `examples/client.py` is the same in Python, and does all of the following itself:

    ``` fish
    python examples/client.py
    ```

    The conversation, after `HELLO`, in the frames described above:

    | The client says               | PowerDeck answers                               |
    |-------------------------------|-------------------------------------------------|
    | `Attach` 1                    | `Decks` 1, and the decks there are              |
    | `Resume` mark                 | `Welcome` if it has those pages, or `SendPages` |
    | `Offer` mark, pages, pictures | `Welcome`, or `Refused` and why                 |
    | `StillHere`, every second     | nothing, or `WhoAreYou`: attach again           |
    | `Leave`                       | nothing. The pages go grey at once.             |

    - The **mark** is any text that stands for all you would send. A checksum of it will do. It must differ when the pages do, and be the same when they are the same.
    - `Decks` comes again whenever a deck is plugged in or unplugged. Work your pages out anew for those decks, and answer with `Resume` and their mark, as before.
    - PowerDeck acknowledges each message with `ACK` as well.
    - A client that says nothing for 3.5 seconds counts as gone.
    - An `Offer` can come at any time, to change the pages. Only keys that differ are drawn.
    - Names are for good: the pages are kept under the name of the client, its ZeroMQ identity.

    Each message is an array in CBOR: its number, and then its fields.

    | To PowerDeck | Number | Fields                                           |
    |--------------|--------|--------------------------------------------------|
    | `ShowPage`   | 0      | deck, page number                                |
    | `ShowState`  | 1      | deck, page number, key, state                    |
    | `Attach`     | 2      | version of the protocol, which is 1              |
    | `Resume`     | 3      | mark                                             |
    | `Offer`      | 4      | mark, list of pages, list of pictures            |
    | `StillHere`  | 5      |                                                  |
    | `Leave`      | 6      |                                                  |
    | `ShowSheet`  | 7      | deck, name of a page of yours: brings it forward |
    | `ShowFaceOf` | 8      | deck, name of a page of yours, key, state        |

    | From PowerDeck | Number | Fields                                    |
    |----------------|--------|-------------------------------------------|
    | `Pressed`      | 0      | deck, page number, page name, key         |
    | `Released`     | 1      | the same                                  |
    | `Decks`        | 2      | version of the protocol, list of decks    |
    | `Welcome`      | 3      |                                           |
    | `SendPages`    | 4      |                                           |
    | `Refused`      | 5      | why, for people to read                   |
    | `WhoAreYou`    | 6      |                                           |
    | `CommandDown`  | 7      | the key's command, deck, page number, key |
    | `CommandUp`    | 8      | the same                                  |

    For its own keys a client gets `CommandDown` and `CommandUp` instead of `Pressed` and `Released`, and no other plugin gets those two. Every `CommandDown` has its `CommandUp` with the same command, whatever has happened to the page since.

    What these lists hold are arrays too. Each begins with a 0:

    | Array   | Fields after the 0                                                            |
    |---------|-------------------------------------------------------------------------------|
    | Deck    | serial number, columns, rows, pixels along a key, whether it is connected     |
    | Page    | deck (empty for every deck), its name for you, its title, list of keys        |
    | Key     | place, command, what comes next, state to start in, list of states            |
    | State   | text, text size (0 for the usual), text colour, background, name of a picture |
    | Picture | name, the bytes of the file                                                   |

    - A key's place counts from 0 at the top left. States count from 1.
    - The command is any text of yours. PowerDeck only hands it back. Empty, the key tells you nothing.
    - What comes next is what the deck does by itself: `[0]` nothing, `[1]` the key's next state, `[2, name]` another page of yours, `[3]` the first page that is not a client's.
    - Colours are such as `#ff8800`. An empty one is white for text, and black behind it.
    - Pictures are files in any format that PowerDeck reads, animated ones too, up to 20 MB each.
    - If anything in an offer is wrong, none of it is used, and `Refused` says what it is.

### Where they meet

At `powerdeck.sock` in `$XDG_RUNTIME_DIR`, which only you can open. To use another place, set `POWERDECK_PLUGINS` for both. For plugins on other machines, that is `tcp://*:5556` for PowerDeck, and `tcp://its-address:5556` for the plugin. With `off`, there are no plugins.

**There is no password and no encryption**, so with `tcp` anyone who can reach that port can see your key presses and change your pages. Keep it to a network you trust.

Only the window and the background take plugins, not `powerdeck run`.

## Packages

- **AUR**: the PKGBUILD is in `packaging/aur/powerdeck`. `make release` tags a version and publishes it, and asks before each.
- **AUR, already built**: after that, `make aur-bin-publish` puts the built files on the GitHub release and publishes `powerdeck-bin`, which installs them.
- **Hackage**: `make upload-candidate` puts up a version to look over, `make publish` makes it permanent, and `make docs-publish` adds the documentation.
- **Flathub**: see `packaging/flatpak/README.org`.

## How the core fits together

`Model`  
each deck as plain data. A new deck is usually one record.

`Protocol`  
pure functions from intent to USB reports, and from reports to events.

`Image`  
decodes, scales and encodes. A still is a one-frame animation. WebP uses libwebp directly, SVG and labels librsvg and Pango, everything else JuicyPixels. Scaling is done in C, in `cbits/fit.c`.

`Image.Cache`  
keeps scaled pictures on disk, until their files change.

`Gallery`  
draws buttons in the background and keeps them. Pictures are read once, and only lettered again when a label changes.

`Layout`  
pages, buttons and their faces. A key press is a pure step to the next view, plus effects to carry out.

`Import`  
turns streamdeck-ui settings into a layout.

`Daemon`  
makes a deck follow a shared view of its layout.

`Station`  
opens decks as they come, each with its own view.

`Plugins`  
the router that plugins connect to, if built with it. `Message` is what is said, `Sheets` turns what clients send into pages, and `Client` is their side of it.

`Keystrokes`  
reads, records and sends keys and text.

`Focus`  
says which application has the focus, on each desktop.

`KDE`  
presses keys in Wayland sessions, KDE's or not, and says what has the focus in KDE's. With `cbits/kde.c`.

`Settings`  
PowerDeck's own file, readable JSON.

`Bundle`  
pages with their pictures in one file, and what they can do.

`Zip`  
the little of the zip format that takes.

`Steam`  
what Steam's games are called.

`Autostart`  
starting at login, by an entry in the desktop's autostart folder.

`Mirror`  
keeps the old program's settings in step, both ways.

`ui/Main.hs`  
the window. It follows the same view as the deck, so either can change it and both show it.

`ui/tray.c`  
the icon in the status bar, a StatusNotifierItem.

`ui/Gtk.hs`  
the little of GTK 4 that takes, called through its C interface. Generated bindings depend on the compiler and on the GTK they were generated from. This builds in seconds with any of either.

`Transport`  
a record of functions, so a fake deck can replace the real one. The tests use it, and glomming and a virtual deck can too.

`HID`  
the real transport, over hidapi. `-f hidraw` picks the hidraw backend instead of libusb.

`Deck`  
one reader, one writer and a player per animated key. Each key holds only its newest frame, so when USB is slow, frames are dropped and the animation stays on time.

## Architecture

We shall have macrosets, both default and application-specfic, which will allow users to publish and share their macros with each other. We will tie nothing to the specific serial number of the streamdeck, aside from macroset-streamdeck binding during the initial startup.

For streamdeck of various sizes, some intelligent way of mapping a macroset from a bigger streamdeck to the smaller one.

The following button macros and configuration entails:

- Image
- Caption
- CLI Commands
- DBus commands
- Keystrokes
- ??? page switch (do we want to do it this way? NO)
- Brightness
- Raw Text (similar to keystrokes, but typable text)
- Application-specific macro functions (like sending a URL to a browser). This can simply be using the raw text as an injection to a %seuence in the command!

### <span class="todo TODO">TODO</span> Features \[0/8\]

- [ ] Global and per-application macrosets (Pages can belong to an application now.)
- [ ] Per login session handling, entailing a daemon and session clients
- [ ] Root-level command capability for properly-enabled login sessions (Gefahr!!!)
- [ ] Glomming – Ability to selectively gang streamdecks together, creating an even bigger virtual streamdeck. Or use them inpedently. One usecase for a virtual glomming is to use a bigger streamdeck for the functionality, and the smaller one for navigation. But that will be in the hands of the user. How we present this visually is an open question. I say we limit the glomming to just 2 or 3 streamdecks. But maybe a power user may want to glom 5 or more? So why limit?
- [ ] Application presets – drag and droppable into macroset from application specific presets. While we don't want to get into doing this specifically for every Linux application and game out there, we enable the community to do this.
- [ ] Chain reactions – tying multiple keys to a single key? Yes.
- [ ] Multistate icons
- [ ] Plugin architecture? (There is a first version now, over ZeroMQ: see Plugins.) Streamdeck Windows has <https://developer.elgato.com/documentation/stream-deck/sdk/plugin-architecture/> which uses websockets for communication. We can also have a plugin architecture that is similar, but do we use Websockets? Or DBus? DBus, bitches!!! We can follow a similar registration architecture. Do we want to use JSON for that? Maybe.

## Credits

The protocol was worked out from [python-elgato-streamdeck](https://github.com/abcminiuser/python-elgato-streamdeck) by Dean Camera. `tools/golden.py` records what that library sends, and `tools/settings.py` writes settings with streamdeck-linux-gui's own code, for the tests to compare.

Much of the code was written with Claude, Anthropic's AI.
