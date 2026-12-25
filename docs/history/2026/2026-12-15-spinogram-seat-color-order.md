## 2026-12-15 — Spinogram seat color order

Updated the shared spinogram palette so ascending outcome indices move from
lighter shades to darker shades. The general result chart already supplies
ascending seat values; the reform chart now does the same instead of reversing
its index. Across both chart paths, more elected candidates therefore appear
darker.

Verification: inspected both `spineColor` call sites and their seat ordering.
Tests were not run.
