#!/usr/bin/env python3
"""desk-video.py REC-DIR OUT.mp4 [--title TEXT] [--font TTF]: a video of a desk-run.py --record run --
the screen at twice its size in a dark bezel, the stylus where it touches, the run's say: captions
beside it, after a title card (from the guest's first picture) -- 1280 x 720 at 30 frames a second, H.264 (ffmpeg)."""
import os, sys, json, argparse, subprocess
from PIL import Image, ImageDraw, ImageFont

ap = argparse.ArgumentParser()
ap.add_argument('rec'); ap.add_argument('out')
ap.add_argument('--title', default='Modus on the Palm Tungsten|E2')
ap.add_argument('--sub', default='simulated: QEMU machine palmte2, 16 MB')
ap.add_argument('--font', default=os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                               '../../../glass/fonts/IosevkaTerm-Regular.ttf'))
ap.add_argument('--fps', type=int, default=30)
a = ap.parse_args()
frames = json.load(open(f'{a.rec}/frames.json'))
# from the guest's first picture (before it, QEMU's own "not initialized" screen)
t0 = next((f['t'] for f in frames if f['img'] != frames[0]['img']), 0)
frames = [dict(f, t=f['t'] - t0) for f in frames if f['t'] >= t0]
W, H, S = 1280, 720, 2
SX, SY = 60, 40                              # the screen's place (640 x 640)
big, mid, small = (ImageFont.truetype(a.font, n) for n in (34, 28, 20))
BG, BEZEL, FG, DIM, ACC = (24, 26, 30), (52, 56, 62), (236, 236, 232), (150, 152, 156), (110, 160, 230)

def wrap(d, text, font, width):
    lines, line = [], ''
    for w in text.split():
        t = (line + ' ' + w).strip()
        if d.textlength(t, font=font) > width and line: lines.append(line); line = w
        else: line = t
    return lines + ([line] if line else [])

base = Image.new('RGB', (W, H), BG)
d = ImageDraw.Draw(base)
d.rounded_rectangle((SX - 24, SY - 24, SX + 640 + 24, SY + 640 + 24), 28, fill=BEZEL)
d.text((SX + 700, 60), a.title, font=big, fill=FG)
d.text((SX + 700, 104), a.sub, font=small, fill=DIM)
ff = subprocess.Popen(['ffmpeg', '-y', '-loglevel', 'error', '-f', 'rawvideo', '-pix_fmt', 'rgb24',
                       '-s', f'{W}x{H}', '-r', str(a.fps), '-i', '-', '-c:v', 'libx264', '-preset', 'slow',
                       '-crf', '20', '-pix_fmt', 'yuv420p', '-movflags', '+faststart', a.out],
                      stdin=subprocess.PIPE)
card = base.copy(); dc = ImageDraw.Draw(card)
dc.rectangle((SX, SY, SX + 640, SY + 640), fill=(10, 10, 12))
dc.text((SX + 320, SY + 290), 'Modus', font=big, fill=FG, anchor='mm')
dc.text((SX + 320, SY + 340), 'a Common Lisp desk for a 2005 handheld', font=small, fill=DIM, anchor='mm')
for k in range(3 * a.fps): ff.stdin.write(card.tobytes())
cache, i, n = {}, 0, int(frames[-1]['t'] * a.fps) + a.fps
for k in range(n):
    t = k / a.fps
    while i + 1 < len(frames) and frames[i + 1]['t'] <= t: i += 1
    f = frames[i]
    if f['img'] not in cache:
        cache.clear()
        cache[f['img']] = Image.open(f'{a.rec}/{f["img"]}').convert('RGB').resize((640, 640), Image.NEAREST)
    im = base.copy(); im.paste(cache[f['img']], (SX, SY))
    d = ImageDraw.Draw(im, 'RGBA')
    if f['pen'] and f['down']:
        x, y = SX + f['pen'][0] * S, SY + f['pen'][1] * S
        d.ellipse((x - 11, y - 11, x + 11, y + 11), fill=(230, 80, 60, 110), outline=(230, 80, 60, 230), width=2)
    if f['say']:
        head, _, body = f['say'].partition('|')
        d.text((SX + 700, 200), head, font=mid, fill=ACC)
        y = 250
        for line in wrap(d, body, small, W - (SX + 700) - 40):
            d.text((SX + 700, y), line, font=small, fill=FG); y += 30
    ff.stdin.write(im.tobytes())
ff.stdin.close(); ff.wait()
print(f'desk-video: {a.out} ({n / a.fps:.0f} s)')
