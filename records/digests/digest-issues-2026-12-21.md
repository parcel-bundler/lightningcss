# Issue digest 2026-12-21 (sweep)

| Issue | Type | Status | Sev | Action | Summary |
|---|---|---|---|---|---|
| #1451 | bug | duplicate of #337 | high | close dup | nameless `animation` shorthand -> `animation:none`; PR #879 fixes, its review is unposted |
| #1032 | bug | confirmed | high | invite PR | `:is()` collapse with pseudo-elements in `:global()`/`:deep()`; contributor patch correct, tests pass |
| #1103 | bug | confirmed | medium | label bug | invalid declaration drops the whole keyframe silently (keyframes parse with default options + filter_map(Result::ok)) |
| #595 | bug (comment) | confirmed | medium | ask new issue/PR | `+` sign dropped in token lists (`7n+1` -> `7n1`, `--r:a+1` -> `a1`); branch partial (lengths) |
| #1165 | feature | confirmed | medium | invite PR | scoped declarations branch works; logical fallbacks drain gap (pre-existing class) |
| #1396 | regression | confirmed | medium | invite PR | proposed fix matches ours; fork unreachable |
| #137 | bug | confirmed | medium | invite PR | discussion #1412 branch matches root cause (sequential condition folding) |
| #794 | bug | confirmed | low | invite PR | JVrachnis branch correct, also fixes #1019 |
| #1401 | regression | confirmed | low | invite PR | dirtyvanity branch correct |
| #1442 | feature | needs decision | low | drafts flag? | computed var() names; WebKit-only draft syntax; PR #1452 drops fallbacks |
| #1443 | bug | needs decision | low | label / decide | position `left`/`0%` -> `0` changes computed value only; PR #1444 costs 1 B each |
| #1441 | infra | needs decision | low | decide | npm trusted publishing: workflow ~5 lines + 25 package configs |
| #1450 | feature | feature | low | label | make PropertyId::with_prefix/add_prefix pub (mask prefixes) |
