---
name: design-docs
description: >-
  Write and maintain design docs: dated, point-in-time records of how we
  decided to solve one large problem. Use this when the user asks for a design
  doc, a proposal, an RFC, or a plan to be written down, when a task is large
  enough to need one (it spans several components, changes data or state, or
  has more than one reasonable approach), or when updating the status or
  outcome of an existing design doc.
---

# Design docs

A design doc records what we thought when we set out to solve one large
problem. It's a snapshot, not a living doc: once accepted, its body is never
rewritten to match the code. Living docs (overview, architecture, data and
state, conventions, ADRs, invariants, glossary) describe the code as it is
now; a design doc explains how and why it got that way.

## Where design docs live

1. Follow the repo's existing convention if it has one. Look for directories
   such as `design`, `doc/design`, `docs/design`, `rfcs`, or `proposals`, and
   match their format, naming, and index.
2. Otherwise put them in a `design` directory beside the repo's other docs
   (at the top level if it has none), named `YYYY-MM-DD-<slug>.md` and dated
   the day the draft starts. The slug is a few lowercase words joined by
   hyphens.
3. Keep an index in that directory (`index.md`, or `index.org` in a literate
   repo) with a table of every design doc, newest first: its date, a link to
   it, and its status. Add a row for each new doc, and update the status
   there whenever it changes in the doc.
4. In a literate repo (one with a `Lilac.toml`), write the doc as an Org
   document instead, and follow the `lilac-literate-programming` skill. It
   tangles no code; it only gets woven. Don't list it in the `index` block of
   `design/index.org`, which holds only the template: design docs are
   historical, so they stay out of the site contents, and the table is how
   readers find them.

## Permalinks

Link every claim about existing code to the code, with a permalink pinned to
a commit SHA. Never link through a branch name: branches move.

- Use a commit that's on the remote, or the link won't resolve for anyone
  else. Take the merge-base of the current commit and the remote's main branch
  (`git merge-base HEAD origin/main`, or in jj,
  `jj log -r 'heads(::@ & ::main@origin)' --no-graph -T commit_id`).
- Record that SHA as the doc's `Base`, and use it for every link in the doc.
- For a GitHub remote, link as
  `https://github.com/<owner>/<repo>/blob/<sha>/<path>#L<start>-L<end>`. For
  other hosts, use their equivalent. With no web host, write
  `<path>:<start>-<end>@<short-sha>`.
- Link to the smallest range that supports the claim: a function, not a file.
- In a literate repo, link to the block instead, with an Org link such as
  `[[id:<doc-id>::<block-name>][<block-name>]]`, so that Lilac checks it.
  Still record the `Base`.

## Template

Keep the whole doc readable in about ten minutes. Most docs need only a page
or two. Cut background before cutting alternatives.

```markdown
# <Title: the problem or the change, not the solution's code name>

- Status: Draft
- Base: <full commit SHA>
- ADRs: <links to related ADRs, if any>

## Objective

What we want to achieve, in a few sentences, or as a short numbered list of
the questions that this doc answers. A reader who stops here should know
what the doc is for.

## Background

What a reader needs in order to follow the rest: how the code works today,
with permalinks, and any prior art. Give separate topics their own
subheadings.

## Problem

What hurts, for whom, and how we know. Link to the code involved.

## Constraints

What any solution must do or must respect. Under a "Non-goals" subheading,
list what a reader might reasonably expect this to solve but that it won't.

## Solution Design

The main section: the design that solves the problem and achieves the
objective. Give each part of the design its own subheading. Name the pieces
that change and how they interact, and discuss each risk next to the part
it affects. If the structure changes, include a before-and-after diagram as
source (see below).

## Alternatives considered

Each real alternative, and why we rejected it. Include doing nothing.

## Future work

Optional. Follow-ups that this design makes possible or leaves for later,
one subheading each.
```

## Open questions

Write each open question where it comes up, as a paragraph starting with
**Q<n>:**, followed by an empty paragraph starting with **A<n>:** for the
user's answer. Once a question is answered, fold the answer into the
surrounding prose and remove the pair. Number the questions from 1 within
each doc, and never reuse a number.

## Diagrams

Draw a diagram only where structure changes: which pieces exist and what
depends on what, or how state moves. Write it as source in a fenced code
block, so that it diffs like text. Use the diagram language the repo already
uses (Mermaid, D2, PlantUML); otherwise use Graphviz DOT. Keep each diagram
under about a dozen nodes, and name nodes the same way the code does.

## Writing it

- Read the code before writing about it. Every statement about the current
  state needs a permalink; if you can't find the code that supports it, don't
  state it.
- Keep what is from what we propose: "Background" holds facts about the
  code, and "Solution Design" holds what we intend.
- Only list alternatives that someone could seriously choose, and give each
  one the strongest case for it before saying why we rejected it.
- When the user hasn't decided something, ask it as an open question. Don't
  pick an answer and present it as settled.
- Show the user the draft and ask for their review before committing it.

## Status and lifecycle

A design doc's status is one of:

- **Draft**: still being written.
- **Proposed**: ready for review.
- **Accepted**: we've agreed to build it.
- **Implemented in <release>**: built, and shipped in that release (or
  "Implemented in <commit>" if the repo has no releases). An Outcome line
  says how it went.
- **Partially implemented in <release>**: some of it is built. Say which
  part, in the status or in an Outcome line.
- **Abandoned**: we won't build it. An Outcome line says why.
- **Superseded by <link>**: a later design doc replaces it.

Link the release to its release notes if the repo has them.

Only the user changes a status to Accepted, Abandoned, or Superseded. You can
propose a change, but don't make it on your own.

Until a doc is accepted, edit it freely. After that, change only:

- the Status line, and the doc's row in the index,
- the ADRs line,
- an Outcome line, added below the ADRs line, which says in a sentence
  or two what was actually built and where it differs from the design, with
  permalinks pinned to the commit that finished the work,
- typos and broken links.

If the design itself changes, write a new design doc that supersedes the old
one, and link the two both ways.

## ADRs

A design doc and an ADR (a short, living record of one architectural
decision) may be related, but neither implies the other. A design doc that
makes an architectural decision may lead to an ADR. An ADR may also come
first, and a later design doc then bends the codebase toward it. When the
two are related, link them both ways, and list the ADRs on the design doc's
ADRs line.
