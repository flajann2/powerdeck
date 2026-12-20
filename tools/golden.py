"""Records what python-elgato-streamdeck sends, for test/Spec.hs to compare.

    pip install streamdeck pillow
    python3 tools/golden.py
"""
import io, os
from PIL import Image, ImageDraw
from StreamDeck.Devices.StreamDeckMini import StreamDeckMini
from StreamDeck.Devices.StreamDeckNeo import StreamDeckNeo
from StreamDeck.Devices.StreamDeckOriginal import StreamDeckOriginal
from StreamDeck.Devices.StreamDeckOriginalV2 import StreamDeckOriginalV2
from StreamDeck.Devices.StreamDeckPlus import StreamDeckPlus
from StreamDeck.Devices.StreamDeckXL import StreamDeckXL
from StreamDeck.ImageHelpers import PILHelper

OUT = os.path.join(os.path.dirname(__file__), "..", "test", "fixtures")

class Recorder:
    def __init__(self, pid): self.pid, self.log = pid, []
    def product_id(self): return self.pid
    def close(self): pass
    def write(self, b): self.log.append(("o", bytes(b)))
    def write_feature(self, b): self.log.append(("f", bytes(b)))

DECKS = [(0x60, StreamDeckOriginal), (0x6D, StreamDeckOriginalV2), (0x63, StreamDeckMini),
         (0x6C, StreamDeckXL), (0x9A, StreamDeckNeo), (0x84, StreamDeckPlus)]

def deck(pid, cls):
    d = cls.__new__(cls); d.read_thread = None; d.device = Recorder(pid); return d

with open(f"{OUT}/protocol.txt", "w") as f:
    for pid, cls in DECKS:
        for what in ["brightness 37", "reset 0", "stream 0"] + [f"image {k} {n}" for k in (0, 3, 5) for n in (2, 1016, 2017)]:
            d = deck(pid, cls); op, *a = what.split(); a = list(map(int, a))
            if op == "brightness": d.set_brightness(a[0])
            if op == "reset": d.reset()
            if op == "stream": d._reset_key_stream()
            if op == "image": d.set_key_image(a[0], bytes(i * 7 % 251 + 1 for i in range(a[1])))
            for kind, b in d.device.log:
                # Trailing padding is left out; the total length is kept.
                f.write(f"{pid} {what.replace(' ', ',')} {kind} {len(b)} {b.rstrip(bytes(1)).hex()}\n")

# A picture with no symmetry, and how each deck wants it turned.
pic = Image.new("RGB", (72, 72), (20, 30, 40)); dr = ImageDraw.Draw(pic)
dr.rectangle((4, 6, 50, 16), fill=(250, 40, 30)); dr.rectangle((4, 6, 12, 60), fill=(30, 200, 60)); dr.ellipse((46, 44, 66, 64), fill=(60, 90, 250))
pic.save(f"{OUT}/corner.png")
for name, pid, cls in [("v2", 0x6D, StreamDeckOriginalV2), ("mini", 0x63, StreamDeckMini), ("plus", 0x84, StreamDeckPlus)]:
    fmt = dict(PILHelper._get_key_image_format(deck(pid, cls)) if hasattr(PILHelper, "_get_key_image_format") else deck(pid, cls).key_image_format())
    fmt["size"], fmt["format"] = (72, 72), "BMP"
    Image.open(io.BytesIO(PILHelper._to_native_format(pic.copy(), fmt))).convert("RGB").save(f"{OUT}/corner-{name}.png")

# Animations with partial frames and transparency, the cases decoders get wrong.
fs = []
for i in range(5):
    im = Image.new("RGBA", (48, 40), (0, 0, 0, 0)); dr = ImageDraw.Draw(im)
    dr.rectangle((2, 2, 12, 12), fill=(255, 0, 0, 255)); dr.ellipse((6 + i * 6, 14, 20 + i * 6, 28), fill=(0, 120, 255, 255)); fs.append(im)
ms = [40, 80, 120, 200, 60]
fs[0].save(f"{OUT}/moving.webp", save_all=True, append_images=fs[1:], duration=ms, loop=3, lossless=True)
fs[0].save(f"{OUT}/moving.gif", save_all=True, append_images=fs[1:], duration=ms, loop=0, disposal=2)
Image.new("RGBA", (30, 20), (200, 100, 50, 128)).save(f"{OUT}/still.webp", lossless=True)
for kind in ("webp", "gif"):
    im = Image.open(f"{OUT}/moving.{kind}")
    for i in range(im.n_frames):
        im.seek(i); im.convert("RGBA").save(f"{OUT}/moving-{kind}-{i}.png")
