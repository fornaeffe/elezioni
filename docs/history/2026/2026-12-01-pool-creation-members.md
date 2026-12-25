# Require members when creating a pool

The [advanced editor](../../../web/src/lib/politics/editor/AdvancedEditor.svelte)
now keeps the name and members inside the creation dialog until confirmation.
A name and at least two members enable confirmation. The pool saves as one edit
and opens in the editor. Cancelling discards the dialog draft.

The dialog and existing pools share the
[member editor](../../../web/src/lib/politics/editor/PoolMembersEditor.svelte).
The shared search combobox renders its dropdown inside a native dialog when
used there, so the options remain interactive. The two-member minimum applies
to creation through this dialog.

`npm run check` passed with zero diagnostics. Sixteen Chromium editor tests
passed, including a creation regression test and an updated assertion for the
existing pool's member rows. The creation test also passed at a 375-pixel
viewport. The general mobile screenshot test was excluded because it writes
screenshots into the checkout.
