# General message diagnostics

General warnings and information messages now show their diagnostic code at
the end of the description in parentheses. Removed the per-message disclosure
from `GeneralMessages`; informational messages are visible without expanding a
section. Chamber, law reference and TODO reference remain visible when present.

Verification: inspected the resulting diff and ran the Svelte autofixer on the
updated component; it reported no issues. No test suite was run.
