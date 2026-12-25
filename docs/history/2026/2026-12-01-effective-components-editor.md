# Effective components in the politics editor

The advanced **Componenti** section now shows one disclosure per component in
the effective filings of the active law and renewed chambers. It uses the
same membership resolver as vote generation, so historical members take
precedence over the list’s automatic component in each chamber.

M01 offers direct references for sole list members and saves new references to
historical components for M01. M02 offers direct references for automatic
components in the renewed chambers, where references apply before filing
constraints. Automatic M02 components expose their applicable numeric
assumptions. Hidden parameters and declarations stay in the draft when the
user changes the model or scenario.

`npm run check` passed with zero diagnostics. All 45 scenario unit tests and
five focused Chromium editor tests passed. Browser coverage includes component
visibility, chamber renewal, model switches, saved values, list deletion and
the shared reference grid. The browser fixture checks the editor without
executing election simulations.

The follow-up removed channel-level visibility rules. When a component
supports direct references, the editor uses the shared common, Camera and
Senato fields for every renewal. M02 execution still rejects chamber-specific
references outside the renewal. Svelte checks, eight editor model unit tests
and three focused Chromium tests passed, including visibility of all three
fields under a Senate-only renewal.
