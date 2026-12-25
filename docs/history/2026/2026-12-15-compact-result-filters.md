# Compact result filters

The mean results, simulated vote percentages, election probabilities and
territorial elected-results sections now share `ResultFilters.svelte`. It owns
the compact field layout and spacing, replacing duplicate section styles.
Fields retain their natural width and wrap onto additional rows when their
container cannot fit them; individual fields can shrink to the container width.
Territorial explanations follow the filters so they do not interrupt the row.
Selection, loading and disclosure behavior are unchanged.

Verification: `npm run check` passed with zero errors and warnings. The Svelte
autofixer reported no issues or suggestions in all five changed components.
No browser visual review or long acceptance campaign was run.
