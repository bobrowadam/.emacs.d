# Align trees and verify zoom

- Show three levels with leaves beside folded and open branches; reserve the fold slot on
leaves. Fallback triangles can be wider than spaces, so string-width doesn't prove alignment.
- Use cell = (window-font-width window 'default) and (space :align-to (,(* column cell)))
spacers; numeric targets use the frame font. Budget truncation from (window-body-width window
'remap) minus title column and suffix.
- After (redisplay t), compare (car (pos-visible-in-window-p POS WINDOW t)) for visible
siblings and parent-to-child indent times cell. Repeat after toggling a fold; capture.
- Zoom: wrap probes in with-selected-window. Try text-scale-set 2, -2, 0 and
global-text-scale-adjust, letting idle redraws run. Check ellipsis, title length and fields
without manual refresh. Reflow from a buffer-local text-scale-mode-hook too.
