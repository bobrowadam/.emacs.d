# Validate Pi compatibility before switching live runtimes

Read the official coding-agent CHANGELOG across intervening releases and installed docs and declarations. Audit Node, CLI, RPC, models, authentication, extension lifecycle and persistence against selected private and bundled extensions. Separate existing failures and transport problems from regressions.

After workspace install, run SMOKE for the target. Verify :extension-pi matches it. This uses an isolated profile, local mock and real SideSession, not the live provider. Inspect the retained temporary directory on failure. Distinguish registration, fresh startup, compilation and exercised workflows. Test persistence, compaction, reopening, observation, reflection and recall on synthetic data. Use (doc 'mentat-checks).

With approval exercise a default-provider turn or report it untested. Verify approved config changes in live Emacs; use bob/compile-and-load-init-file for init. Report shell and Emacs executables and versions, installed vs declared pins, checks, retained runtimes, sessions reloaded and sessions still on old code. Don't restart Emacs or repeat state changes without evidence.
