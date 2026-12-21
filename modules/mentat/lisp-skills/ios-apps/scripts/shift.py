"""Print per-frame vertical content shift (px) of a video's text area."""
import subprocess, sys
import numpy as np

path, start, dur = sys.argv[1], sys.argv[2], sys.argv[3]
w, h = 300, 650
raw = subprocess.run(["ffmpeg", "-v", "error", "-ss", start, "-t", dur, "-i", path,
                      "-vf", f"fps=60,scale={w}:{h},format=gray", "-f", "rawvideo", "-"],
                     capture_output=True, check=True).stdout
frames = np.frombuffer(raw, np.uint8).reshape(-1, h, w).astype(np.float32)
# Text area between the toolbar and the composer.
top, bottom = 90, 560
out = []
for a, b in zip(frames, frames[1:]):
    pa, pb = a[top:bottom].mean(1), b[top:bottom].mean(1)
    best = min(range(-40, 41), key=lambda s: np.abs(pa[max(0, s):len(pa) + min(0, s)] -
                                                   pb[max(0, -s):len(pb) - max(0, s)]).mean())
    out.append(best)
print(" ".join(map(str, out)))
moves = [i for i, s in enumerate(out) if s]
gaps = np.diff(moves) if len(moves) > 1 else []
print("frames", len(out), "moving", len(moves), "sizes", sorted(set(out)),
      "gap(frames) median", np.median(gaps) if len(gaps) else None, "max", max(gaps) if len(gaps) else None)
