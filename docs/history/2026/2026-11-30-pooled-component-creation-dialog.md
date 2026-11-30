# Pooled component creation dialog

Moved pooled-component creation into the shared native `Dialog`, opened by a
“Crea raggruppamento” button. The dialog now asks only for the pool name. After
confirmation, the new pool opens in the editor so its components can be added
there. Existing pools can be edited down to zero members.

The model input projection includes a pool only when it has at least two
members. A one-member pool resolves to its original component in list
memberships and component references; an empty pool contributes no component.
This keeps incomplete editor drafts out of the fitted pool basis while
preserving support when a one-member pool is referenced.

Verification: the Svelte autofixer reported no issues for `AdvancedEditor.svelte`
and `LazySection.svelte`. Automated checks were not run.
