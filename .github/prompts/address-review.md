---
name: address-review
description: Address code review comments and reply to them
---

# Address Code Review Comments

Inspect every unresolved review thread on the current pull request with `gh`,
fix all actionable comments (keeping tests, snapshots, generated files, and
coverage aligned), reply to every comment on my behalf, and resolve each thread
only after replying and pushing any fix.

When a comment identifies a repeated inconsistency, fix every relevant
occurrence rather than only the cited line. Follow `AGENTS.md` for generated
files, versioning, `NEWS.md`, snapshots, coverage, delegating statistics to
`statsExpressions`, validation, and PR delivery; follow `update-dependencies`
for dependencies or the R version, and `maintain-ci` for GitHub Actions. Use
clear American English for user-facing prose while preserving package names,
code identifiers, API names, and published titles exactly. Report the live PR
and check state without claiming in-progress CI is green.
