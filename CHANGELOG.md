# Changelog for PowerDeck

## Not yet released

- Other programs can bring pages of their own, over ZeroMQ, with keys, states and pictures. Their keys tell them when they are pressed and released. While such a program is away its keys are grey, and they come back to life with it, without being sent again. They are told the size of every deck, and again when that changes, to fit their pages to it. The README has the protocol, and there is a module for clients, `PowerDeck.Plugins.Client`, and an example in Python
- With such a program connected, it hears of a press in about a millisecond, not up to ten
- The window says what a key tells another program, and Try It tells it
- A new deck in place of the only other one gets a copy of its pages, under its own serial number. Until now it used those of the other, so with both connected they shared them, even at different sizes
- Undo leaves alone what such programs have sent since
- Dark labels have a white edge, not a black one that smudged them
- The library: `serveWith` and `Press` have a new type, `From`, for where a key was. `Look`, `Layout` and `View` have new fields, `faded`, `pageClients` and `around`, and `Action` has `Tell`. `welcome` is new in Station

## 0.1.6.0

- Import can add pages to those you have, instead of replacing them. They come after yours, and what leads from one of them to another still does
- Export This Page saves only the page on show, with its pictures, to share it
- A new page no longer gets the number of a removed one that a key still leads to
- Games from Steam are shown by their names instead of numbers such as `steam_app_620`. Pages that were named after the number get the name too
- With plugins, PowerDeck stops at once. The part that listens to them did not notice that it should stop, and was given up on after two seconds
- The library: a new module Steam, `onlyPage` in Bundle, `addIn` in Station, and `follow` there takes all the names that an application goes by

## 0.1.5.0

- Import and Export in the Deck menu, for PowerDeck's own files and streamdeck-ui's
- Export with Pictures puts all pages and their icons in one `.powerdeck` file
- Before anything is imported, a warning, and a list of every command it can run, text it can type and key it can press
- Dim the deck, or wake it, from the icon in the status bar
- Keystrokes can be keys only some keyboards have, by streamdeck-ui's names for them, such as `calc`, `mail`, `undo` and `102nd`
- Keystrokes work in games. On Hyprland and Sway PowerDeck now presses the keys itself, with the codes a keyboard has for them. With wtype, the first came out as Escape there. It is only needed for characters that your keyboard layouts do not have
- Keys stay down for as long as the one on the deck is held, so they repeat, and games see them held. Several can be held at once. Series of keys are sent once, as before
- A switch to record exact keys, for games, by their place on the keyboard, such as `key_q`
- Keystrokes arrive sooner: on those desktops, within a few milliseconds of the press
- Tests for typing, and for how long it takes. `make test LATENCY=0` leaves out the latter
- Only files are read as pictures, not devices, and none over 200 MB
- The library: new modules Bundle and Zip, and `View` has a new field, `rest`. `record` in Keystrokes takes one argument more, and `hold` is new there

## 0.1.4.0

- Keys press keys and type text, in the application that has the focus. Record them in the window, or write them as in streamdeck-ui. On Hyprland and Sway (with wtype), KDE, and X11 (with xdotool). Right on any keyboard layout
- Keystrokes and text brought over from streamdeck-ui now work
- Pages can belong to an application, and come forward with it. When it loses the focus, the page before comes back. Choose from every application that is open, on any workspace, or give the page its name
- Icons load much faster: scaling them takes a small part of the time it did, and the results are kept on disk for the next start
- Icons whose files change are shown anew, without a restart
- What is on show is drawn before the other pages
- The library: new modules Keystrokes, Focus, KDE and Image.Cache. `Layout` and `View` have a new field each, and the notice `NotYet` has become `CouldNotType`
- Also needs wayland-client, xkbcommon and zlib

## 0.1.3.0

- Postillon, for the plugins, comes from Hackage, version 0.2

## 0.1.2.0

- Copy a key and paste it on another, on any page
- Plugins: other programs can follow key presses and releases, show pages and switch states, over ZeroMQ. With examples in Haskell and Python. In the AUR packages, or when built with `make build PLUGINS=1`

## 0.1.0.1

- Upper bounds on the libraries it needs
- `make release` tags master, also in a jj repository

## 0.1.0.0

- New core: deck discovery, keys, dials, touch, brightness
- Animated WebP and GIF on keys
- `run` and `pages`: use and see the pages set up in streamdeck-ui
- A GTK window for seeing and changing pages, with undo
- Runs in the background, with an icon in the status bar
- PowerDeck's own settings file, with streamdeck-ui's kept in step
- SVG icons and text labels
- Makefile, and a package for the AUR
- Replaces the earlier single-module sketch and the Stack/hpack setup, whose 2020 snapshot predates the GHC version the core needs
