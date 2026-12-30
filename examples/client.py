#!/usr/bin/env python3
# /// script
# dependencies = ["pyzmq", "cbor2"]
# ///
"""A small PowerDeck client in Python: a program that brings its own page to the deck.
It has a lamp to switch and a counter. Stop it, and its keys go grey. Start it again,
and they come back.

The README has the protocol, under "Pages from a program".
"""

import hashlib
import os
import sys
import time

import cbor2
import zmq

NAME = "python-client"
PROTOCOL = 1
# To PowerDeck
ATTACH, RESUME, OFFER, STILL_HERE, LEAVE, SHOW_SHEET, SHOW_FACE_OF = range(2, 9)
# From PowerDeck
DECKS, WELCOME, SEND_PAGES, REFUSED, WHO_ARE_YOU, COMMAND_DOWN, COMMAND_UP = range(2, 9)
# What a key does by itself
STAY, NEXT_FACE, HOME = [0], [1], [3]


def face(text, background="", picture="", size=0, colour=""):
    return [0, text, size, colour, background, picture]


def key(place, command, *faces, then=STAY, state=1):
    return [0, place, command, then, state, list(faces)]


LAMP = b"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 100 100">
<circle cx="50" cy="38" r="20" fill="#fde68a"/><path d="M42 62h16v8H42z" fill="#e5e7eb"/></svg>"""


def design(count):
    """The pages, and the pictures on them. It could look at the decks, for their size."""
    keys = [
        key(0, "lamp", face("Off", "#26262c"), face("On", "#92400e", "lamp"), then=NEXT_FACE),
        key(1, "count", face(f"Count\n{count}", "#1e3a8a")),
        key(2, "", face("Home"), then=HOME),
    ]
    return [[0, "", "main", "Python", keys]], [[0, "lamp", LAMP]]


def where_to_meet():
    chosen = os.environ.get("POWERDECK_PLUGINS")
    if chosen == "off":
        sys.exit("POWERDECK_PLUGINS is off.")
    if chosen:
        return chosen
    if "XDG_RUNTIME_DIR" not in os.environ:
        sys.exit("Set POWERDECK_PLUGINS to where PowerDeck listens.")
    return "ipc://" + os.environ["XDG_RUNTIME_DIR"] + "/powerdeck.sock"


def main():
    socket = zmq.Context.instance().socket(zmq.DEALER)
    socket.setsockopt(zmq.IDENTITY, NAME.encode())
    socket.setsockopt(zmq.LINGER, 1000)
    socket.setsockopt(zmq.SNDHWM, 10)  # no point in piling up messages while it is away
    socket.connect(where_to_meet())
    sent = 0

    def say(*wish):
        nonlocal sent
        try:
            socket.send_multipart([b"DATA", cbor2.dumps(sent), cbor2.dumps(list(wish))], zmq.NOBLOCK)
            sent += 1
        except zmq.Again:
            pass

    def pages():
        what = design(count)
        return hashlib.sha256(cbor2.dumps(what)).hexdigest(), *what

    count = 0
    say(ATTACH, PROTOCOL)
    spoke = time.monotonic()
    try:
        while True:
            if socket.poll(1000):
                kind, *rest = socket.recv_multipart()
                match cbor2.loads(rest[1]) if kind == b"DATA" else None:
                    case [what, *_] if what == DECKS:
                        say(RESUME, pages()[0])
                    case [what] if what == SEND_PAGES:
                        say(OFFER, *pages())
                    case [what] if what == WELCOME:
                        print("The page is on the deck.", flush=True)
                    case [what] if what == WHO_ARE_YOU:
                        say(ATTACH, PROTOCOL)
                    case [what, why] if what == REFUSED:
                        print("PowerDeck:", why, file=sys.stderr)
                    case [what, command, deck, page, place] if what in (COMMAND_DOWN, COMMAND_UP):
                        print(command, "down" if what == COMMAND_DOWN else "up", flush=True)
                        if (what, command) == (COMMAND_DOWN, "count"):
                            count += 1
                            say(OFFER, *pages())
            if time.monotonic() - spoke > 1:
                say(STILL_HERE)
                spoke = time.monotonic()
    finally:
        say(LEAVE)


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        pass
