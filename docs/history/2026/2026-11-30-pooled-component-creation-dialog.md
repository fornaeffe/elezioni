# Pooled component creation dialog

Moved the new pooled-component form out of the advanced editor flow and into
the shared native `Dialog`, opened by a “Crea raggruppamento” button. Existing
pools remain visible in the editor. Cancel and Escape clear the draft, while a
successful creation closes the dialog and clears its state; failed edits leave
the dialog open for correction.

Verification: the Svelte autofixer reported no issues for
`AdvancedEditor.svelte`. Automated checks were not run.
