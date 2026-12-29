#!/usr/bin/env python3
# /// script
# dependencies = ["pyzmq", "cbor2"]
# ///
"""A small PowerDeck plugin in Python, to start from. It does what Plugin.hs does:
says which keys are pressed and released, and a number typed here shows that page.

What can be said is in src/PowerDeck/Plugins/Message.hs. In CBOR, each of those is
a list: the number of the constructor, counted from 0, and then its fields.
"""

import os
import sys

import cbor2
import zmq

# From PowerDeck
PRESSED, RELEASED = 0, 1
# To PowerDeck
SHOW_PAGE, SHOW_STATE = 0, 1


def where_to_meet():
    chosen = os.environ.get("POWERDECK_PLUGINS")
    if chosen == "off":
        sys.exit("POWERDECK_PLUGINS is off.")
    if chosen:
        return chosen
    if "XDG_RUNTIME_DIR" not in os.environ:
        sys.exit("Set POWERDECK_PLUGINS to where PowerDeck listens.")
    return "ipc://" + os.environ["XDG_RUNTIME_DIR"] + "/powerdeck.sock"


class PowerDeck:
    """A connection to PowerDeck. Each plugin needs a name of its own."""

    def __init__(self, name):
        self.endpoint = where_to_meet()
        self.count = 0
        self.socket = zmq.Context.instance().socket(zmq.DEALER)
        self.socket.setsockopt(zmq.IDENTITY, name.encode())
        self.socket.setsockopt(zmq.LINGER, 1000)  # or it may never stop
        self.socket.connect(self.endpoint)
        self.socket.send(b"HELLO")

    def ask(self, *wish):
        self.socket.send_multipart([b"DATA", cbor2.dumps(self.count), cbor2.dumps(list(wish))])
        self.count += 1

    def show_page(self, page, deck=""):
        """An empty deck means every deck."""
        self.ask(SHOW_PAGE, deck, page)

    def show_state(self, page, key, state, deck=""):
        self.ask(SHOW_STATE, deck, page, key, state)

    def hear(self):
        """What happened, or None if PowerDeck only said it got our message."""
        kind, *rest = self.socket.recv_multipart()
        return cbor2.loads(rest[1]) if kind == b"DATA" else None


def main():
    powerdeck = PowerDeck("python-example")
    print(f"Connecting to {powerdeck.endpoint}. Press a key on the deck, or type the number of a page.")
    poller = zmq.Poller()
    poller.register(powerdeck.socket, zmq.POLLIN)
    poller.register(sys.stdin, zmq.POLLIN)
    while True:
        ready = dict(poller.poll())
        if powerdeck.socket in ready:
            match powerdeck.hear():
                case [what, deck, page, name, key] if what in (PRESSED, RELEASED):
                    did = "pressed" if what == PRESSED else "released"
                    print(f"Key {key} {did}, page {page} ({name}) of deck {deck}", flush=True)
        if sys.stdin.fileno() in ready:
            line = sys.stdin.readline()
            if not line:
                poller.unregister(sys.stdin)
            elif line.strip().isdigit():
                powerdeck.show_page(int(line))


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        pass
