# Responsive vote-percentage boxplots

`web/src/lib/results/ResultCharts.svelte` now gives boxplots a full chart-grid
row at desktop widths. Previously the single selected vote-percentage chart
occupied half the grid, leaving the other half empty, while labels were capped
at 180px and truncated.

The label column now grows with available width, up to 360px. Long labels wrap,
including names without spaces. The existing phone layout keeps labels above
their plots. One shared column width and gap align the axis with every plot;
the previous axis offset omitted the 10px row gap.

Responsive plot widths require no calculation or statistics changes: boxes,
whiskers and inline outliers already use percentage coordinates, and streamed
outlier canvases already fill their plot area. Bar-chart layout is unchanged.

Verification:

- `npm run check`: zero errors and warnings.
- Svelte autofixer: no issues; its general suggestion about existing dialog
  `bind:this` references was outside this layout change.
- Focused Chromium check of the actual bundled component with synthetic short,
  long and unbroken labels at viewport widths 390, 800, 1440 and 1920px: no
  horizontal overflow or clipped labels; axis and plot bounds aligned exactly.
  Plot widths were approximately 358, 528, 1038 and 1518px, with the tested
  interquartile box retaining its 35% proportional width after resizing.

The browser check isolated the shared chart component; no production simulation
or long acceptance campaign was run.
