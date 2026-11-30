# Pooled component editor rows and removal

The pooled component editor now shows each pool member on its own row, with the
component name and a danger-styled trash button aligned in one trailing column.
The list has a maximum width and a subtle row background on hover or keyboard
focus. Removing a member is available when the pool has more than two members;
the control is disabled for a two-member pool so the editor cannot leave a
one-member pool. Use “Rimuovi raggruppamento” to remove the whole pool instead.

Verification: the Svelte autofixer reported no issues or suggestions for
`AdvancedEditor.svelte`. No app tests or acceptance campaigns were run.
