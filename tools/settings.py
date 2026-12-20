"""Writes a settings file with streamdeck-linux-gui's own code, for test/Spec.hs.

    pip install --no-deps streamdeck-linux-gui
    python3 tools/settings.py
"""
import json, os, shlex
from streamdeck_ui import config
from streamdeck_ui.model import ButtonMultiState as M, ButtonState as B, DeckState

OUT = os.path.join(os.path.dirname(__file__), "..", "test", "fixtures")
FX = "test/fixtures"
one = lambda b: M(0, {0: b})
deck = DeckState(buttons={
    0: {0: one(B(text="Translate", command="fish -c \"translate\"", icon=f"{FX}/moving.webp")),
        1: one(B(text="Page 2", switch_page=2, font_color="#ffcc00", font_size=16, text_vertical_align="middle")),
        2: M(1, {0: B(text="Off", switch_state=2, background_color="#802020"), 1: B(text="On", switch_state=1, background_color="#206030")}),
        3: one(B(icon=f"{FX}/star.svg", brightness_change=10)),
        4: one(B(text="Gone", icon="/nowhere/lost.png")),
        14: one(B())},
    1: {0: one(B(text="Back", switch_page=1)), 7: one(B(text="Größe\n100 %", write="hello", keys="ctrl+c", text_horizontal_align="right", text_vertical_align="top")),
        8: one(B(text="Nowhere", switch_page=9))},
    4: {0: one(B(text="Far page"))},
}, brightness=70, display_timeout=1800, brightness_dimmed=10, page=0)
config.write_state_to_config(f"{OUT}/settings-v2.json", {"CL01A0": deck})
json.dump({"streamdeck_ui_version": 1, "state": {"OLD1": {"buttons": {"0": {"3": {"text": "Hi", "command": "true"}}, "1": {}}, "brightness": 50, "page": 1}}},
          open(f"{OUT}/settings-v1.json", "w"), indent=1)

with open(f"{OUT}/commands.txt", "w") as f:
    for c in ['fish -c "translate"', "a  b\tc", "'it is' \"so\"", 'x"y z"w', r'a\ b', r'"say \"hi\" \n"', "bash -c 'a && b | c'", "''", "''  x", "--k='v w'", "", "   ", '"open', "'open", "end\\", "naïve 'grüße'"]:
        try: r = shlex.split(c)
        except ValueError: r = None
        f.write(json.dumps([c, r]) + "\n")
