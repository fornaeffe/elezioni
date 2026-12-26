# Project TODO

This is the active task list. Record completed work and evidence according to
[project history](docs/history/README.md). Order work by dependencies and update
tasks when the evidence changes; detailed execution plans belong near their work.

Keep in mind that links with a line number might point to the wrong line if, in the 
meantime, the linked file has been edited and the link has not been updated.

## Future work

- [x] Fix the readonly palette test blocking acceptance preparation type checks;
  verify cloned list identity without mutation. See
  [verification](docs/history/2026/2026-12-26-default-palette-readonly-test.md).
- [x] Verify AVS + PD + M5S against the completed default archive through both the
  search core and IndexedDB/worker. The user resolved the display discrepancy
  by restarting the dev server; see [evidence](docs/history/2026/2026-12-26-majority-default-archive-verification.md).
- [x] Default majority searches to intact coalitions in mixed agreements, with an
  opt-out and minimality over admissible subsets; reduce family grouping and DOM
  costs. See [verification](docs/history/2026/2026-12-26-majority-coalition-constraints-and-ui.md).
- [x] Replace mean-ranked majority suggestions with progressive, certified minimal
  nuclei at configurable probability levels, reinforcement families and retained
  results on interruption. See [contract](docs/tasks/politics-majority-search.md)
  and [verification](docs/history/2026/2026-12-26-progressive-minimal-majorities.md).
- [x] Rename the majority details component to `PoliticsMajorityStats`, move
  selection clearing into Parliament's filters and align tests with the revised
  labels. See [verification](docs/history/2026/2026-12-26-parliament-majority-stats.md).
- [x] Show selected mean seats, median total seats and majority probability in
  Parliament's center for the active chamber, sharing the composer's aggregation.
  See [verification](docs/history/2026/2026-12-26-parliament-selection-statistics.md).
- [x] Keep Parliament hover highlighting across seat gaps and clear it in the
  central semicircle or outside the chart. See
  [verification](docs/history/2026/2026-12-26-parliament-stable-hover.md).
- [x] Replace the Parliament SVG group's rectangular focus outline with seat
  focus styling while preserving legend keyboard indicators. See
  [verification](docs/history/2026/2026-12-26-parliament-focus-indicator.md).
- [x] Preserve each Parliament dot's position and unit ownership when switching
  between lists and coalitions, including fractional-seat rounding. See
  [verification](docs/history/2026/2026-12-26-parliament-stable-grouping.md).
- [x] Integrate the majority composer into Parliament with dot/legend selection,
  complete/partial coalition rings and shared selection across views. See
  [verification](docs/history/2026/2026-12-26-parliament-majority-selection.md).
- [x] Preserve majority-search identity during result-session teardown, preventing
  missing results and cancellation against a replacement session. See
  [verification](docs/history/2026/2026-12-26-majority-session-teardown.md).
- [x] Verify default list/coalition reordering against manifests, refresh local
  release packaging and remove order assumptions from palette/filing tests. See
  [verification](docs/history/2026/2026-12-26-default-order-packaging.md).
- [x] Add the majority composer with correlated probabilities, median seats and
  up to twenty suggestions selected by unit count and mean seats. See
  [verification and limitations](docs/history/2026/2026-12-26-majority-composer-implementation.md).
- [ ] Add a per-fixed-candidate result section, showing for each fixed candidate
  the election probability, global and for each of its slots (if filed in more 
  than one slot).
- [ ] Add an analysis similar to https://github.com/fornaeffe/valore_voto:
  from a result of at least 1000 simulations let the user open a page that:
  - ask the user in which college he want to simulate a vote increment
  - computes, for that college, for each simulation in results and for each list
    in that college, a new result obtained adding a fixed amount of votes to the
    list (define the votes amount in order to expect significant results with
    1000 simulations)
  - show results in an UI similar to the UI of https://github.com/fornaeffe/valore_voto:
    - effect of a vote to the selected list onto election probabilities of other
      lists, in the same college or nationwide (this last choice is new with respect
      to https://github.com/fornaeffe/valore_voto)
    - most effective vote score, as designed in https://github.com/fornaeffe/valore_voto,
      counting nationwide effects.
- [ ] For about 5-6 seconds the politics page stay non-interactive on opening.
  Inpsect and diagnose the problem, and propose a fix if easily feasible, 
  otherwise evaluate a visual representation of the not-yet-ready state (other
  than the status box: it correctly represent a working status, but controls
  in the page are rendered as enabled, whereas they're not yet ready to be used).
- [ ] Correct meaningful local support for future filed lists without historical
  candidature/support, including Sud chiama Nord in Molise/Basilicata. Separate
  historical absence from future filing zeros; choose an explicit local estimate
  or scenario reference before implementation. I17 prevents the observed
  corrective zero-vote award without correcting generation; keep other zero-quota
  blockers. Luca rejected an automatic sole-college pass. See the
  [generation diagnosis](docs/politics-reform-2026-generation.md#filed-lists-without-local-history).
- [ ] Review Git-tracked sources and generated artifacts, recording their sizes,
  provenance and reproducibility. Define which belong in Git, which should be
  downloaded or regenerated, and how to preserve historical evidence and exact
  dependencies needed by saved scenarios. Document checksum/version review,
  mutable upstream endpoints, cache retention and clean-clone preparation.
  Apply resulting tracking-policy changes only after that review. See the
  17 November source-update entry in migration history.
- [ ] Align politics previous-law and regional contracts, editor, worker 
  behavior and results 
  presentation to reform counterparts: only unavoidable differences due to 
  different law should be accepted. This should resolve the previous-law Camera flipper dead end exposed by the shared
  pre-preparation-migration default (seed `politiche-2027`, 1,000 requested runs,
  simulation 584): it should be treated as uncomputable run, and the rest of
  simulations should proceed unperturbed. See
  [workspace boundaries](docs/web-workspaces.md#defaults-and-compatibility) and
  the 2 November workspace entry in migration history. Note that if the generator
  has changed since the failure discovery, the same seed may not generate the 
  failure any more. Make regional result storage follow Common Politics' behavior.
  Then reassess the `resultId` guard in `GeneralMessages`; if no problems
  arise, keep only the `messages-general` path.
- [ ] Move the content of `web` to the project's root, correcting paths 
  accordingly.
- [ ] Review the codebase and search for possible simplifications and cleaning.
  Simplify where a simpler code still provides the desired result. If runtime
  checks cover cases that can be fully covered by better type definitions and
  typecheck at compile time, move that coverage to better type definitions.
- [ ] Review npm scripts and remove unused ones.
- [ ] Review docs, remove stale, outdated or unused information, rearrange useful
  information in a rational and understandable set of files with a clear index.
  `docs/history` organization is already ok, do not rearrange it. Move `model-drafts`
  to `research/vote-generation`.
- [ ] Let the user enter fixed vote counts and perform a single scrutiny (e.g.
  applying a new scrutiny algorithm to a previous election result, possibly 
  adapted; or setting national fixed shares and choosing a deterministic 
  algorithm to calculate the local votes)
- [ ] Add short-term forecasts of the **current election's final scrutiny result**
  from incomplete incoming returns. Keep this separate from forecasting subsequent
  elections and from the historical-result availability fallback. Preserve timestamped
  section/municipality snapshots, reporting completeness and denominator consistency;
  model geographically uneven reporting, missing returns and revisions without
  treating missing counts as zero. Validate uncertainty and final-result predictions
  on chronological counting snapshots before exposing a dedicated live-count workflow.
- [ ] Implement the municipal workflow.
- [ ] **Deferred editors (D14)**: follow the approved
  [D14 editor perimeter](docs/common-politics-scenario/guidelines.md#history-and-advanced-controls-d14).
  The merger must preserve, validate and execute their scenario settings without
  requiring these UI editors. Keep model-specific meanings and inactive values;
  use structured controls without an embedded raw JSON editor. Apply those editors
  to all workflows (not only politics) if applicable.
  - [ ] Add historical-source/poll editors: supported poll additions and edits,
    selection and exclusions with reasons, citation/method/availability metadata,
    and scenario-owned observations without modifying bundled originals. New
    historical election datasets remain a data-preparation task.
  - [ ] Add model-specific historical-selection controls: show M01's automatic
    latest eligible Camera/Senato pair and eligible Camera polls; expose M02's
    selected historical elections, paired sources and supported poll contexts.
    Do not turn M01's automatic policy into an arbitrary source selector.
  - [ ] Add supplied-vote/preference editors under the applicable law, organized
    by chamber, college and list/candidate. Cover every retained representation,
    validity evidence and provenance; show which generated inputs are replaced,
    restore generation on removal, and preserve missing versus explicit zero.
  - [ ] Add model-setting/profile editors: retained M02 forecast submethods,
    scale, regional profile correlation and reference mode; chamber-dependence
    and reform preference profiles; M01 partial named observations with
    add/edit/remove/enable controls, distinct from complete M02 observations.
    Select registered profiles rather than adding a general profile-definition
    editor; keep version identities read-only.
- [ ] **Additional model drafts evaluation**. Do it in research\vote-generation 
  folder. For each model, follow the steps until completion or until evidence of
  model unusability.
  - [ ] **Deferred M06 research:** specify and validate its grouped-history endpoint
    law, missing/new-component support and full-list accuracy before browser acceptance.
  - [ ] Evaluate model draft [M08](docs/model-drafts/M08v0.0.1.md)
    - [x] Check model internal consistency and completeness ([review](research/vote-generation/m08-review.md))
    - [ ] Define remaining model details
    - [ ] Choose a research fitting framework/library/software
    - [ ] Fit the model with progressively complex synthetic fixtures, then with
      real data and default scenario, optimizing priors and fitting parameters;
      assess if model refactor will improve performace without changing the 
      underlying principles.
    - [ ] Generate, fit and optimize model variants (e.g. regional variation)
  - [ ] If the model completed evaluation successfully, 
    test the predictive capacity of successful model variants on the same metrics
    of the [previous research comparison](research/vote-generation/campaign-2026-11/protocol.md).
    Target performances comparable to M01 2.0.0 and M02 3.0.0. 
  - [ ] If any draft model fail this test,
    check if its predictive capacity can be optimized, if yes optimize and
    repeat the test.
  - [ ] If at least one model passes the test:
    - [ ] check if it can be made running in browser. If browser fitting is 
      feasible, plan for a whole browser computation;
      otherwise plan for a once-in-a-while data-preparation fitting and a prefit
      only browser simulation. Raise the computational limit to 12 hours for 
      fitting + simulation,
      30 minutes for simulation with default prefit, on this machine, with 
      default scenario and an appropriate number of workers. Optimize for 
      performance as much as possible without noticeably changing generated 
      distributions, even if the computational time is under the limit.
    - [ ] add the model to production alongside current accepted models, 
      adapting the pipeline and editor accordingly.
- [ ] Add foreign-seat simulation under the applicable foreign-voting law,
  including its current territorial divisions, seat endowments, votes,
  preferences and candidate proclamations. Keep its inputs and calculations
  separate from domestic admission, bonus and caps, then compose accurately
  labelled whole-chamber results.
- [ ] Evaluate modelling of the $0$ component from poll's "will abstain" answers.
- [ ] Evaluate explicit modelling of party cessation date (i.e. a ceased party
  is not included in poll's "other" component). Discuss the date to which priors
  should refer to, for parties ceased at the reference date.
- [ ] Model away-from-home voter distribution using sourced or explicitly
  assumed residence-to-temporary-domicile flows, eligibility and turnout.
  Attribute votes to the legally applicable destination college, conserve
  electors/votes without double counting, and test geographic and joint-bonus
  sensitivity. Distinguish voting-population movement from legal census data
  used for seat apportionment.

