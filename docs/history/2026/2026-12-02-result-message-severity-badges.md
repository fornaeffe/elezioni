# Result message severity badges

Added error, warning and information badges to the general and simulation
message sections. Counts use distinct severity and diagnostic-code groups,
matching the simulation message summary. Stored general messages now return
whole-result group counts alongside each page, counted during the existing
three streaming passes. `ResultSection` renders the
badges in error, warning, information order, omits zero counts and accepts an
initial open state; both message sections request that state when errors exist.

The Svelte autofixer reported no issues for the three changed components.
Tests and acceptance campaigns were not run. General message paging retains its
existing three passes over stored diagnostics.
