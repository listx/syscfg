---
name: fresh-living-docs
description: >-
  Create or refresh a repo's living docs: the overview, architecture, data
  and state, conventions, decisions (ADRs), invariants and sharp edges, and
  glossary, which must always describe the code as it is now. Use this when
  the user asks to refresh, check, update, or write high-level docs, when
  the default branch (main or master) moves, such as after merging a series
  into it, when preparing a release, or when asked whether the docs still
  match the code.
---

# Keeping living docs fresh

A repo's high-level docs come in two kinds. Design docs are point-in-time
records, handled by the `design-docs` skill; never rewrite them here. The
seven living docs below describe the code as it is now, and a refresh makes
them true again after the code changes. Humans review the code through these
docs, so they hold only what a reviewer needs; anything deeper is left to
searching the code.

## When to refresh

Refresh the living docs only for the default branch (`main` or `master`),
on whichever of these the repo uses. Call that commit the target.

- A release candidate: a commit on the integration branch (such as `next`)
  that the user has chosen to become the next release. Commit the refresh
  on top of it. Once the user is happy with the docs, they fast-forward the
  default branch to it.
- The default branch itself, after it moves, such as after a series is
  merged into it. Commit the refresh on top of its tip, before anything else
  is merged.

Rules for both:

- The living docs belong to the maintainer's refresh, which runs in its
  own session, with its own context and maybe another model. A session
  working on an ordinary series doesn't own them. Leave them alone there,
  even when the series makes them wrong, and list the claims it affects in
  the cover letter instead (see the `ddx-series` skill). Series merge in any
  order, so broad doc changes in them would conflict. Don't change the docs
  on an integration branch outside a release candidate either.
- The one exception is a minimal edit that the series can't do without,
  such as an invariant that it introduces: one claim, in as few words as
  possible. Don't reword, reorganize, redraw diagrams, or add ADRs, and
  don't touch the `Fresh-as-of` line. Name code by its identifiers, not
  permalinks, since the series' commits aren't on the remote yet. List the
  edit in the cover letter too. When in doubt, list it there and don't
  edit.
- The user is the maintainer of the docs. They may review the refresh as a
  series, approve it directly, or write it themselves. Ask which, if they
  haven't said.

## Where the docs live

1. Follow the repo's existing convention if it has one.
2. Otherwise put them beside the repo's other docs (at the top level if it
   has none), as `overview`, `architecture`, `data`, `conventions`,
   `invariants`, and `glossary`, plus a `decisions` directory with one file
   per ADR and an index. Use `.md`, or `.org` in a literate repo.
3. In a literate repo (one with a `Lilac.toml`), follow the
   `lilac-literate-programming` skill. Unlike design docs, living docs are
   current, so list them in the `index` block of their `index.org`, where
   they appear in the site contents. If the repo already has a glossary
   (such as Org glossary terms in its docs), extend that instead of starting
   a new one.

## The Fresh-as-of line and links

Each living doc starts with a line naming the commit that it last described
correctly, and that commit's date:

    Fresh-as-of: <full commit SHA> (<YYYY-MM-DD>)

- Use the target's commit. It must be on the remote, or the links won't
  resolve for anyone else, so ask the user to push it if it isn't. When the
  default branch is fast-forwarded to a release candidate, that commit lands
  on it with the same SHA.
- The SHA is the source of truth. The date is only for a reader's first
  glance, so the commit's date (`git show -s --format=%cs <sha>`) is enough.
- Pin every permalink in the doc to that SHA, linking to the smallest range
  that supports the claim, as the `design-docs` skill describes. In a
  literate repo, link to blocks with Org `id:` links instead.
- Bump the SHA on every refresh, even when nothing else in the doc changes.

## The seven docs

Describe something only if a reviewer of a change would need it to notice
that the change broke something. Keep diagrams as source in the doc, in the
diagram language the repo already uses, otherwise Graphviz DOT, under about
a dozen nodes each, with nodes named as the code names them.

### Overview

What the project is, who it's for, and the main problems it solves, each
linked to where the code handles it. Diagram: the system as one node, with
the users and external systems around it.

### Architecture

The main pieces, what each is responsible for (linked to its code), and how
they depend on each other. Then two or three key flows, each a numbered
path through those pieces for one representative operation. Diagram: one
graph of the pieces and their dependencies, plus one copy per flow with
that flow's edges numbered and highlighted.

### Data and state

The main entities and how they relate, where state lives (database, files,
memory, caches), which piece owns and changes each part, and the lifecycle
of anything with one. Diagram: an entity-relationship graph, and a state
machine for each entity whose lifecycle matters.

### Conventions

The recurring idioms and patterns, such as error handling, how modules are
laid out, naming, and design patterns like observers or builders. Give each
a sentence on when to use it and a link to a canonical example to copy. If
the code is moving from one pattern to another, say which one new code
should use. It can also cover language-specific matters, such as the style
guide that the code follows for each language, and where it departs from
it.

### Decisions

One ADR per significant architectural decision: one that changes the shape
of the system, such as its pieces, their boundaries, how they communicate,
or where state lives. Number them in order, and never renumber them:

    # ADR-<n>: <decision, in a few words>

    Status: Proposed | Accepted | Superseded by ADR-<m>
    Design doc: <link, if one led to it>

    Context: why a decision was needed.
    Decision: what we chose.
    Alternatives: what we rejected, and why, in a sentence each.
    Consequences: what follows from it, good and bad.

Keep an index of all ADRs with their statuses. ADRs grow instead of being
rewritten: once accepted, an ADR's body doesn't change, and a reversed
decision gets a new ADR that supersedes the old one. Add new ADRs as
Proposed. Only the user accepts them.

### Invariants and sharp edges

What must always stay true, and the non-obvious traps, such as an
initialization order that matters or code that looks dead but is loaded
dynamically. Link each one to the code that upholds it, and to the test that
checks it if there is one. Mark those without a test as unchecked, so that
they're candidates for one.

Performance targets are invariants too, such as how long the test suite may
take in CI, how many milliseconds a frame may take to render, or how long a
server waits before timing out. Link each to the benchmark or check that
measures it.

### Glossary

Domain terms, in alphabetical order, each with a one-sentence definition and
a link to the identifier that implements it. Note where the code's name
differs from the domain's.

## Creating the docs

When a doc doesn't exist yet, read the code and write it from scratch, with
the target as its `Fresh-as-of` commit (see "When to refresh"). If the
user asks for the docs at another time, use the commit that they name,
which must be on the remote. Read the design docs too: they
explain decisions that the code can't. Write the docs in the order above,
since each later one leans on the pieces that the architecture names. Show
the user each doc before committing it.

## Refreshing the docs

1. **Find the range.** For each doc, take its `Fresh-as-of` SHA as the old
   commit, and the target as the new one.

2. **Read every commit message** in the range, oldest first, with the list
   of files each commit changed (`git log --reverse --stat <old>..<new>`).
   Read merge commits too: a merge of a reviewed series may carry its cover
   letter. Also read every design doc added, or whose status changed, in
   that range.

   Read every change to the living docs themselves in the range, too
   (`git log -p <old>..<new> -- <docs>`), whether a series made it under
   the exception in "Rules for both" or someone edited a doc by hand.
   Check the claims that those changes added or changed like any other, in
   step 4.

   Treat the messages as the source of truth for what changed and why. Read
   a commit's diff only when its message and file list together aren't
   enough to judge which docs it affects: the message is too thin (such as
   "fix" or "wip"), or the commit changed files that the message doesn't
   account for. A later step may also need a diff, to fix a link.

3. **Sort the commits by doc.** From its message alone, note which docs each
   commit could affect. Most commits affect none: a bug fix inside one piece
   rarely changes the architecture.

   A merge of a ddx series may carry a `Living docs:` list from its cover
   letter, in which the series' author names the claims it affects. Start
   from that list, but still sort the series' commits yourself: the author
   may have missed one.

   Then add to each doc every commit that touched a file it links to,
   whatever the message says, because the claim behind the link may no
   longer hold. The check script lists them, from each doc's `Fresh-as-of`
   commit to the target:

       ~/.claude/skills/fresh-living-docs/check-docs.bb --target <target> --touched <doc>...

   It skips Org `id:` links, so in a literate repo, find the commits that
   changed each linked block yourself:

       git log -s -L '/^#+name: <block>$/,/^#+end_src/:<file>.org' <old>..<new>

4. **Check what the docs say.** For each claim that a sorted commit could
   have made false, read the code at the new commit, and decide whether the
   claim still holds. Rewrite it if it doesn't, or remove it if the thing is
   gone.

   An invariant is different, because it says what the code must do, not
   only what it does. If the code no longer upholds one, the code may be
   wrong, not the doc. Leave the invariant as it is, and report it to the
   user as a likely bug. Change it only if the user says that the code is
   right, or a commit message says that the invariant was dropped on
   purpose.

5. **Fix the links.** For each linked file, check whether it changed in the
   range (`git diff --quiet <old> <new> -- <path>`). If it didn't, re-pin the
   link to the new SHA. If it did, find where the linked code is now, and
   point the link there. Give permalinks to any claim that names code
   without linking to it, such as one that a series added.

6. **Look for what's missing.** Read the messages again, and for each doc ask
   what it should now say that it doesn't: a new piece or dependency, a new
   entity or kind of state, a new pattern, a new architectural decision, a
   new invariant or trap, a new term. Add only what clears the
   bar under "The seven docs", and read the code before writing about it.

7. **Redraw the diagrams.** Change only the nodes and edges that changed.
   Keep the existing order of nodes and edges in the source, so that the
   diagram's diff shows only real changes.

8. **Propose ADRs.** For each architectural decision made in the range that
   no ADR records, whether a design doc or a commit made it, add a Proposed
   ADR. Link it to the design doc, if one led to it.

9. **Bump every `Fresh-as-of` line** to the new commit and its date.

10. **Run the check script** on the docs, from the repo's root:

        ~/.claude/skills/fresh-living-docs/check-docs.bb --target <target> <doc>...

    It reports each `Fresh-as-of` line that is missing, names a commit that
    isn't on the remote or in the target's history, or has the wrong date,
    and each link that isn't
    pinned to its doc's SHA, names a missing file, or points past the end of
    one. Fix what it reports. It skips Org `id:` links, which the build
    checks.

Keep the diff of the docs small, because it's what the user reviews. Leave
prose that's still true alone, even if you'd word it differently, and keep
the order of sections and entries.

## Reporting a refresh

Commit each doc that changed in its own commit, so each can be reviewed on
its own, and put the SHA bumps of the unchanged docs in one more commit.
Each commit message summarizes the changes at the level of the doc, such
as "the architecture gains a cache between sync and the server".

Cite the commit behind each changed claim, in Git's reference format
(`git show --no-patch --format=reference <commit>`), such as "sync now
depends on cache, since 1a2b3c4d (sync: cache server responses,
2026-12-01)". A diff of prose hides what changed in meaning, so if you
publish the refresh as a ddx series, put these claim-by-claim notes in hunk
messages next to the hunks they explain. Otherwise, list them in the commit
message. Then tell the user, briefly:

- what changed in each doc, at that level,
- which commits you had to read the diffs of, and why,
- what you couldn't verify, and why,
- any invariant that the code no longer upholds (see step 4),
- any invariant that lost its test, or design doc whose status looks out of
  date. Propose the status change; don't make it.
