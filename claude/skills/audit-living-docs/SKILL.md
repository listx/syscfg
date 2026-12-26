---
name: audit-living-docs
description: >-
  Audit a repo's living docs (overview, architecture, data and state,
  conventions, architectural decisions, invariants and sharp edges,
  glossary) against the code, independently of how they were last
  refreshed. Use this when the user asks to audit, verify, or double-check
  the high-level docs, or when a scheduled audit runs, such as a monthly
  one.
---

# Auditing living docs

The `fresh-living-docs` skill keeps the living docs current by trusting the
commit messages, and checks only the claims that recent commits touched.
An audit checks the same docs a different way, so that it catches what a
refresh misses: it trusts only the code at one commit, and checks every
claim.

## Stay independent

- Form your own view from the code. Don't read the commit history, the
  refresh commits, or their reports until you have your findings, except to
  trace a finding (see "Trace each wrong claim").
- If you can, run the audit in a fresh session or subagent, not in one that
  wrote or refreshed the docs, so you don't share its blind spots.
- Audit the commit that the user names, or else the tip of the remote's
  default branch (`main` or `master`), where the docs were last refreshed. Call it the audit commit, and
  read the code as it is at that commit.

## Scaling

A large repo won't fit in one context, so don't try to read all of it.

1. Keep the mechanical checks complete. They're greps and file lookups, not
   reading.
2. Check claims from the code they name. Each claim links to the code it
   rests on, so read that code and its immediate callers, not the whole
   repo.
3. Look for omissions in the code's structure, not its bodies: the
   directory tree, build manifests, a symbol index (such as ctags, or an
   LSP's workspace symbols), and churn from `git log --stat`.
4. Lean on integration and end-to-end tests if the repo has them. Run them,
   and read their descriptions, which state the system's behavior in plain
   words. A behavior that a test checks but no doc mentions may be missing,
   and a claim that contradicts a passing test is wrong.
5. Fan out. Give each doc, or each part of the architecture, to its own
   subagent with a fresh context, and merge their findings.
6. When even that's too much, sample by risk, not at random: code with the
   most churn since the last audit, code changed by commits with thin
   messages, claims without tests, and the sections audited longest ago.
7. Rotate. Each section of a doc records its own `Audited` SHA (see
   "Report"). Audit the sections with the oldest first, so that a few audits
   cover everything.

## Mechanical checks

Run these first, over every doc. They need no judgment, so script them where
you can. The `fresh-living-docs` skill's check script already does the first
three, except for links to blocks (Org `id:` links and ldoc's `<# ... #>`
links), which the build checks. Run it from the repo's root:

    ~/.claude/skills/fresh-living-docs/check-docs.bb --target <audit commit> <doc>...

1. Every link resolves: the file exists at the link's SHA, the line range is
   inside it, and in a literate repo, the build passes (it checks the links
   to blocks).
2. Every `Freshness` SHA is on the remote, and every link uses its doc's
   SHA.
3. Every `Freshness` SHA is in the audit commit's history. The script also
   notes how many commits and days behind the audit commit each doc is. A
   doc should be behind only by its last refresh's own commits, and by a
   merge that hasn't been refreshed yet. Report anything more, because it
   means a refresh was skipped.
4. Every identifier that the docs name still exists at the audit commit. Grep
   for each glossary identifier, each piece in the architecture, and each
   entity in data and state.
5. Every node in every diagram names something that exists in the code.
6. Every test that an invariant names still exists. Run those tests if the
   repo's test runner makes that cheap.
7. Each convention's canonical example still follows the convention.
8. The design docs' index matches the docs' own Status lines.
9. Every living doc is listed in the index of `living/`, and the repo's
   starting page links to that index.
10. Every diagram has its source in the doc and a rendered SVG, and
    rendering the source again leaves the SVG unchanged. Report a diagram
    with more than about five nodes.
11. Every invariant has rules under it as its evidence. If the repo keeps
    a list of TODOs, every unchecked invariant or rule has one there.

## Check every claim

For each claim in each doc, read the code that it links to at the audit
commit, plus what that code calls or is called by if the claim is about a
relationship. Decide one of:

- **Holds**, with the code that shows it.
- **Wrong**, with the code that shows what's true instead.
- **Can't tell**, with what you'd need to decide.

A wrong invariant may mean that the code is wrong, not the doc, because an
invariant says what the code must do. Report it as a likely bug, and
don't fix the doc to match unless the user says that the code is right.

Give evidence for every verdict, as a permalink at the audit commit. A
verdict without evidence doesn't count. If you check only some sections
(see "Scaling"), say which.

## Look for what's missing

Compare the docs with the code's own structure, not with the history:

- **Architecture and overview**: list the top-level modules, packages, or
  directories, the build targets, and the external dependencies in the build
  manifest (such as `Cargo.toml`, `package.json`, or a Nix file). Each
  significant one should appear in the docs, or be part of something that
  does. Where a tool can list dependencies between modules (such as
  `cargo tree`, or grepping imports), compare its edges with the diagram's.
  Compare the overview's map with `git ls-tree --name-only <commit>`: each
  top-level directory should be in it, and each path in it should exist.
- **Data and state**: find where state is stored (schemas, migrations,
  files the code writes, caches), and check that each store is in the doc.
- **Conventions**: for each convention, look for code that does the same job
  another way. If the other way is common, the doc should say which is
  preferred.
- **Glossary**: look for domain terms that recur in the code's names and its
  user-facing text but aren't defined.

Report only what clears the bar in `fresh-living-docs`: something a reviewer
of a change would need to notice that the change broke something.

## Trace each wrong claim

For each wrong or missing claim, find the commit that made it so, with tools
such as `git log -S<identifier>` and `git log -L`. Then decide which of these
happened:

- The commit's message and file list didn't reveal the change, so a refresh
  couldn't see it. Quote the message.
- They did reveal it, and a refresh missed it. Name the refresh commit that
  covered that range, if there is one.
- The claim was wrong from the start.

## Red team

If the audit finds nothing wrong, try harder before reporting that. For
each living doc, try to find one claim that isn't true. Look first at
absolute claims ("never", "always", "only"), claims about edge cases or
errors, claims without a test, and claims about the code that changed most
since the last audit. For each, try to build a counterexample from the
code: a path, an input, or a caller that breaks it.

Don't invent a false claim to have something to report. If a real attempt
finds nothing, report for each doc the claim that came closest to failing,
and why it holds.

## Report

Write the findings first, before changing any doc. For each doc, list the
wrong claims, the missing ones, and those you couldn't decide, each with its
evidence and its trace. Then summarize:

- how many claims you checked, and how many held,
- which commits hid changes from their messages, since that's how far a
  refresh can trust the history,
- any mechanical check that failed.

Show the report to the user. Living docs change only for the default
branch (see "When to refresh" in `fresh-living-docs`), so ask the user
whether to fix the findings now, on top of the default branch's tip or a
release candidate, or leave them for the next refresh. To fix them, follow the rules in
`fresh-living-docs` for small diffs and commits, with one commit per doc,
citing the audit's evidence. Leave the claims you couldn't decide for the
user.

Finally, below the heading of each section you audited, add or update a
line naming the audit commit:

    Audited: <audit commit SHA>

Leave each doc's `Freshness` line alone: it records what the last
refresh read, and an audit of some sections doesn't vouch for the rest.
