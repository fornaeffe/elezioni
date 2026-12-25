# Simulation message disclosures

In the simulation message summary, each message cell now shows its diagnostic
title and a native collapsed disclosure containing the first recorded message
description for that code and severity. The diagnostic code appears at the end
of the description in parentheses. `COMMON_CONTRAST_FALLBACK` now has the
display title “Contrasto Camera-Senato stimato”. The diagnostics summary
contract carries the message description so the table can present it without
another archive query.

Verification: inspected the changed code and project diff. No tests were run.
The disclosure description represents the first recorded wording in each
group; groups with varying original wording still expose the existing
“Testi originali” inspection action.
