# Reform browser tests after message severity badges

The seven reported failures followed `eb654e6`. Five territorial statistics
tests depended on the raw summary text before the shared disclosure markup
changed. They now locate the named region. The diagnostic archive test now
expects sections with error badges to open automatically, including legacy
simulation errors and an execution error with zero completed simulations.

The remaining diagnostic test reproduced a general-message paging regression.
Holding page two hid page one and its pagination. The failure snapshot showed
both sections reporting loading during the general request. A standalone probe
that continued past this check also reproduced a failed filter request closing
the simulation disclosure and hiding its error. The original paging and error
assertions remain in the test.

Each section now tracks its worker request independently and ignores superseded
replies. General messages retain the last successful page while paging and after
a failure, with retry using the requested offset. The first successful
whole-result severity counts set the badges and default disclosure state for
the mounted result. Page and filter failures keep the counts and user-selected
disclosure state.

Before the implementation, six of the seven reported cases and four adjacent
cases passed. After implementation, all ten Chromium cases in the reform message
and statistics specs passed on a fresh build. The expanded recovery case checks
loading isolation in both directions, retained pagination, stable badges and
visible errors, and late replies. Ten diagnostic unit tests passed.
`npm run check` reported zero errors and warnings. Verification used focused
suites without an end-to-end performance benchmark.
