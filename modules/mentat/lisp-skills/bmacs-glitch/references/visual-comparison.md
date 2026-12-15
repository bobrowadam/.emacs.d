# Compare visual prototypes

After redisplay, get rect, opacity, and active track flags with
(gpu--decoration-state (gpu--decoration-id HANDLE) FRAME) when the ID is
non-nil. Pass the native ID, not the Lisp handle. This samples drawn state
rather than the properties last sent. It does not report keyframe progress such as
:stroke-end tracing. One snapshot cannot distinguish an animation caught
mid-flight from a stuck one. Ask for two snapshots about a second apart;
an unchanged partial decoration is stuck. Running Mentat cards trace for
0.5 s; scrolling a card back into view recreates it.

For transcript clutter, first replay one peer reply and a run of adjacent
job and peer events. Check what already folds and which links work before
proposing new interactions. Bob prefers muted inline rows for routine
communication, without card backgrounds, borders or extra vertical padding.
Try removing that styling before grouping events: even folded cards can
dominate the conversation. Keep failures needing attention distinct and
verify disclosure, timestamps and session links still work. Replay a
collapsed row between prose and a tool, too: inspect the visible lines on
both sides, since neighboring entries can add gaps even without a card.

For rows that run together or nest, replay consecutive incoming messages
with folded replies, tools, and usage tails. Reopened history can omit
`agent_settled`, so check that each incoming message closes the preceding
display turn and tool group. Inspect invisibility on the separator
newlines: hiding usage may remove the only visible break, pulling the next
row and its `line-prefix` timestamp onto the prior line. After redisplay,
compare each header's visual row and expand one reply at a time. Check
Metal separately for rails or spacers from tools whose entire card is
invisible, including its header.

Gaps came from three places, so check each: a hidden usage row can leave
the blank line before it visible (test INVISIBLE-P per line, not raw
text); mentat--gpu-card-top-spacer adds an overlay gap above the next
card that buffer text never shows; and a one-line session or peer preview
can end with the blank line that separates tool outputs. Also replay a
folded reply with a visible preview immediately before a new assistant
response starting with grouped tools. Capture the redisplayed isolated
frame and verify the outer response outline clears the last preview line:
adjacent buffer lines alone cannot rule out a border crossing the text.
Measure the preview row's pixel bottom with pos-visible-in-window-p and
compare it with the outline rect from gpu--decoration-state. A card's top
spacer and the response chrome's spacer can share one newline at equal
priority, so check which overlay's line-height wins there. After loading
changed card code into an existing fixture, toggle mentat-gpu-cards-mode
off and on before measuring: existing overlays keep their old spacers.

For a requested live demo, run a harmless owned job with a unique label
using START-JOB and let it finish independently. WAIT-JOB or JOB-RESULT
can consume the result before the notification arrives. After delivery,
use save-excursion to find the label in the conversation and check
(get-text-property (point) 'mentat-gpu-card-style) for inline and
(invisible-p (point)) for nil. Do not echo the row in Markdown: a second
lookalike makes the real disclosure harder to identify.

When Bob asks to compare several design approaches before choosing,
offer an HTML prototype as well as Bmacs captures. Put it in its own /tmp
directory, never in the repo. Make each design fill the whole browser
width and add tabs plus number and arrow keys to switch designs. Show one
realistic conversation in every design, with clickable disclosures and
a short rule plus pros and cons for each design. Check each design with
agent-browser screenshots at a wide viewport. Changing only the URL hash
does not rerender the page, so reload or use the switcher instead.

Use the same rendered RPC fixture, theme, font, and frame size for every
variant. Take a baseline, then substitute the drawing code with the
isolated evaluator only; no live reload or product edit is needed. For
views used while an agent works, capture each variant both at the same
in-progress prefix of the fixture and at completion. A finished view can
show details that the running status displaced. If a
variant changes native decorations, clear the old handles and redisplay
before capturing. For animation, capture several phases with the same
crop so a single screenshot does not hide the effect. Check both PNGs with
sips -g pixelWidth -g pixelHeight: the same logical frame can produce
images at different backing scales. Normalize them for visual comparison;
use the native rect in logical pixels to measure size and alignment. For a
mark sized relative to its slot, compare both diameter and center offset,
and try a non-default value through Customize on the same fixture.

For tree alignment, show three levels with leaves beside folded and open
branches. Reserve the fold slot even on leaves. A fallback font can draw
a triangle wider than a space, so equal `string-width` values do not prove
alignment. Measure `cell` with `(window-font-width window 'default)` and
use a pixel spacer such as `` `(space :align-to (,(* column cell))) ``
before each field. Numeric column targets use the frame font, not the
buffer's scaled font. Budget truncation from `(window-body-width window
'remap)` minus the target title column and any suffix, not the prefix length. After `(redisplay t)`, locate each status and
title by its text and compare `(car (pos-visible-in-window-p POS WINDOW t))`.
Require visible positions before comparing them. Check equal sibling X
coordinates and a parent-to-child offset of the specified indent times
`cell`. Repeat after toggling a fold and capture the frame.

For zoom, wrap each isolated action and probe in `with-selected-window`
for the target window; selecting only the frame can leave the evaluator's
scratch buffer current. Try `text-scale-set` at 2, -2 and 0, then zoom both
ways with `global-text-scale-adjust`. Let idle redraws run between calls.
Check the visible ellipsis, title length and field positions without a
manual refresh. For cached layouts, compare both remapped columns and cell
pixels: global zoom can change pixel offsets without changing column count.
Schedule reflow from a buffer-local `text-scale-mode-hook` as well as
window changes, since local zoom need not resize the window.

For typography changes, compare the affected row with its peer row and
ordinary reply text in the same viewport. Inspect the applied `face`, then
verify glyph size with `(font-get (font-at POS WINDOW) :size)` after
redisplay at a visible character. Check inherited weight and foreground
as well as the buffer's face property; a bundled theme can override a
package default. Use a fresh instance for changed `defface` defaults, and
report warm activation separately: reloading a module can leave an
already-declared face intact, and a loaded theme can retain its old spec.

For theme colors, keep the same user message, styled reply and footer in
view. Change only the theme. If cycling live with permission, save the
original `custom-enabled-themes` and `default` face height. Restore theme
precedence, then height in `unwind-protect`; loading a theme can reset zoom.

1. After fontification, inspect `(get-char-property POS 'face WINDOW)`,
   `font-lock-face` and overlays at the actual text. For each named face,
   compare `(face-attribute FACE :background FRAME nil)` with the inherited
   value (last argument `t`); repeat for `:foreground`. Check each surface
   separately: `mentat-user-message-face` can set its own background even
   when `mentat--user-message-surface-face` has a computed tint.
2. Inspect `face-remapping-alist` in both the conversation and its footer
   `(nth 2 (assq WINDOW mentat--footer-pairs))`, where WINDOW shows the
   conversation. Check `(assq FACE face-remapping-alist)` for `default`
   and each text face: `face-attribute` reports frame values, not the
   buffer-local overrides. The footer's `default` can inherit
   `mentat-footer-face`, but the model name can set its own color. Measure
   `mentat-footer-detail-face` and colored spans against that background,
   not the transcript. Compare `(modus-themes-contrast FG BG)` before and
   after for each text/background pair. Aim for at least 5:1 for secondary
   text, including status, timestamps and tool arguments. Check the prompt
   and footer together; a brighter footer can both draw more attention and
   make muted details harder to read.
3. Check `(get FACE 'theme-face)` before changing a fallback. For a thin
   theme entry point, follow its shared face definitions to the palette
   with `(symbol-file 'modus-kanagawa-dragon-palette 'defvar)` or the
   corresponding palette symbol. Prefer a dedicated variant entry such as
   `kanagawa-user-bg` over a global hook when only one variant needs tuning.
4. For Mentat-only contrast, start with `bob/mentat-update-contrast` in
   `init.org`. Preview with `face-remap-add-relative` in the target chat
   and its paired footer. Keep the returned cookies buffer-local and remove
   only those cookies with `face-remap-remove-relative` before reapplying;
   replacing the whole alist can erase the footer surface. For persistence,
   cover both mode hooks for new buffers and theme enable/disable hooks for
   existing ones. Verify ordinary editor buffers keep their own `default`.
   For external themes, attach `custom-theme-set-faces` to the target theme
   in a guarded `enable-theme-functions` hook so `load-theme` reapplies it.
   For local palette edits, reload the shared palette before the theme.
5. Remove temporary preview hooks and restore saved raw attributes, including
   `unspecified`, before testing persistence. Direct `set-face-attribute`
   overrides can survive a theme switch. Cycle target → control → target.
   Snapshot `(copy-tree (assq FACE face-remapping-alist))` in each buffer
   before disabling the theme: removing remaps can mutate earlier samples
   held by reference. Compare against the control's original values, especially
   faces the control leaves inherited. Check `(facep FACE)` before probing
   optional faces; a theme spec can exist before the face is defined.
6. Inspect the captures before
   reporting visual contrast; a resolved face value is not a pixel sample,
   and a screenshot cannot verify a style outside the crop.

When responsiveness matters, compare a typical fixture and a realistically
large batch with the same rows visible in each variant. Measure the actual
command inside the evaluator: take `float-time' before it and after
`(redisplay t)', since rendering can happen after the command returns. Time
opening a capture separately from operating on the replayed view, and check
the collapsed state for work done before disclosure. If the large case
stalls, report the timings and a practical fallback before changing display
policy.
