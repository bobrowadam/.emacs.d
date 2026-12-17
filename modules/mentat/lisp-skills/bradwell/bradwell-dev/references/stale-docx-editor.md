# When docx-proposals fails after switching branches

TEST skips dependency setup when node_modules already exists. If the
pretest build fails on missing DOCX types (for example TextFormatting.lang),
compare the @eigenpal/docx-editor-core version and integrity in the root
package-lock.json with node_modules/.package-lock.json. An older installed
editor can also cause hundreds of unrelated client type errors.

If stale, restore the exact editor tarballs named in the lockfile under
vendor/docx-editor/. A sibling worktree can supply them: verify each
archive's SHA-512 against the lockfile's integrity before copying. Otherwise
use the repo's setup:docx-editor-tarballs script. Check the repo's license
rules for newly needed packages, run npm ci from the affected worktree root,
then rerun TEST. Do not change manifests, lockfiles or application types to
match an old local install.
