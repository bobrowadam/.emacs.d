# Find state missing after restart

1. Read the buffer's values with with-current-buffer, unselected. Trace creation and save
paths: buffer-local state, presets and minibuffer history can use separate stores.
2. For savehist, inspect the data assignments in the live savehist-file. Being listed doesn't
mean a value was written; history recovers queries, not settings.
3. Savehist writes the current value, so a let binding or a lost load race saves nil. Keep
valuable state in a dedicated file written atomically. After moving a variable off savehist,
delq it from live savehist-additional-variables.
