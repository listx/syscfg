---
name: fresh-living-docs
description: >-
  Create or refresh a repo's living docs: the overview, architecture, data
  and state, conventions, architectural decisions (ADRs), invariants and
  sharp edges, and glossary, which must always describe the code as it is
  now. Use this when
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
  such as an invariant that it introduces, or one that the user has agreed
  to change: one claim, in as few words as possible. Don't reword,
  reorganize, redraw diagrams, or add ADRs, and don't touch the
  `Freshness` line. Name code by its identifiers, not permalinks, since
  the series' commits aren't on the remote yet. List the edit in the cover
  letter too. When in doubt, list it there and don't edit.
- Only the user can decide to change or drop an invariant. Once they have,
  edit it in a commit of its own, before the code that relies on the
  change. The commit message says what we promised, what we promise
  instead, why, and who the change affects. A refresh looks for that
  message to tell a dropped promise from a bug.
- The user is the maintainer of the docs. They may review the refresh as a
  series, approve it directly, or write it themselves. Ask which, if they
  haven't said.
- While you rewrite such a series in review, keep each `Freshness` line on
  the target. It moves only if the series is rebased onto a newer one.
- A review of the docs may ask for changes to the code, such as a rename.
  Don't make them in the docs' series, and don't describe them in the docs,
  which describe the code as it is. Add them to the repo's list of TODOs,
  such as a plan doc, in one commit of their own at the end of the series.
  Say which review thread each one came from.

## Where the docs live

1. Follow the repo's existing convention if it has one.
2. Otherwise put them in a directory of their own, `living/`, beside the
   repo's other docs (at the top level if it has none). Name them
   `overview`, `architecture`, `data`, `conventions`, `invariants`, and
   `glossary`, plus a `decisions` directory with one file per ADR and an
   index. Use `.md`, or in a literate repo, `.org` or `.ldoc`.
3. Give `living/` an index of its own. It says what sets the living docs
   apart: they describe the code as it is, as of their `Freshness` commit.
   It lists each doc with a line on what it holds. Then it says which docs
   to read, and in what order (see "The reading order").
4. Link that index from the repo's starting page, such as its README. If
   the starting page says what the project is, keep that to a sentence or
   two, and link to the overview for the rest, instead of repeating it.
5. In a literate repo, follow the `lilac-literate-programming` skill if it has
   a `Lilac.toml`, or `ldoc-literate-programming` if it has an `ldoc.toml`.
   Unlike design docs, living docs are current, so list `living` in the
   `index` block of the top-level `index.org`, and each doc in the `index`
   block of `living/index.org`. In ldoc, list `living/` and the docs in the
   `.contents` of the same two `index.ldoc` files.
   The site contents then show them under a heading of their own. Check in
   the woven site that every doc is reachable from the start page. If the
   repo already has a glossary (such as `::` glossary terms in its docs),
   extend that instead of starting a new one.

### The reading order

Write the reading order as a short algorithm in Knuth's style, adapted to
the repo. Give each step a name in brackets, and phrase each step that
depends on the reader's task as a question:

    Algorithm R (Read the living docs). Given a task in <project>, this
    tells you which living docs to read, and in what order.

    R1. [Overview.] Read the overview, to learn what <project> is for, and
        who uses it.
    R2. [Pieces.] Read the architecture: the pieces, and the flow that
        your task goes through.
    R3. [Data?] If the task touches stored data or state, read the doc of
        data and state.
    R4. [Writing?] If you'll write code, read the conventions.
    R5. [Reviewing?] If you're reviewing a change to <project> itself, read
        the invariants, and check each one that the change could break.
    R6. [Why?] Before changing something that looks odd, look for an ADR
        that explains it. Write a new ADR only if your change goes against
        an existing one. The new ADR supersedes it.

    Look words up in the glossary whenever you meet one you don't know,
    at any step.

## The Freshness line and links

Each living doc starts with a line naming the commit that it last described
correctly, and that commit's date:

    Freshness: <full commit SHA> (<YYYY-MM-DD>)

- Use the target's commit. It must be on the remote, or the links won't
  resolve for anyone else, so ask the user to push it if it isn't. When the
  default branch is fast-forwarded to a release candidate, that commit lands
  on it with the same SHA.
- The SHA is the source of truth. The date is only for a reader's first
  glance, so the commit's date (`git show -s --format=%cs <sha>`) is enough.
- Pin every permalink in the doc to that SHA, linking to the smallest range
  that supports the claim, as the `design-docs` skill describes. In a
  literate repo, link to blocks instead, with Org `id:` links, or with links
  such as `<# <alias>::<chunk-name> #>` in ldoc.
- Bump the SHA on every refresh, even when nothing else in the doc changes.

Link liberally. Links are what make a claim quick to check, and a reader
who jumps to one entry can't rely on a link in another.

- Link each function, type, constant, file, or command that an entry
  names, in every entry that names it.
- Link outside tools and libraries, such as `git push` or a crate that the
  code depends on, to their own docs on the web.
- In a literate repo, if no block covers the line that a claim needs, such
  as one variant of an enum, add a line label to that line and link to the
  label. Labels change the documents that the code comes from, so add them
  in a commit of their own, before the docs.
- Leave plain only what has nothing to link to: the project's own name,
  branch names such as `main`, placeholders such as `<id>`, and generic
  words such as "error".

Links break when the code moves, and that's the point: a refresh finds each
broken link, and checks the claim beside it.

## The seven docs

Describe something only if a reviewer of a change would need it to notice
that the change broke something. Draw diagrams as "Diagrams" below says.

### Overview

What the project is, who it's for, and the main problems it solves, each
linked to where the code handles it. Diagram: the system as one node, with
the users and external systems around it.

End with a map of the repo, so that a reader sees at a glance where things
live. Draw it as a tree in a code block, with the box-drawing lines of
`tree`'s default output and a comment of a few words on each entry:

    .
    ├── docs/
    │   ├── design/      Design docs.
    │   └── living/      These living docs.
    ├── src/             The library and the CLI.
    │   ├── store/       Storage of logs on disk.
    │   └── main.rs      The CLI's entry point.
    ├── tests/           Integration tests, one file per command.
    ├── Cargo.toml       The build manifest.
    └── README.md        The starting page.

- List every top-level directory, and each top-level file that a newcomer
  would open, such as the build manifest or the starting page. Leave out
  boilerplate such as `.gitignore`, unless the project uses it in an
  unusual way.
- Go one level deeper only where a directory holds pieces that the
  architecture names, or files that a newcomer would look for. Never list
  every tracked file. The map is for finding your way, and `git ls-files`
  lists the rest.
- Say what each entry holds, not how it works, and name the doc that says
  more where one does. Line the comments up in one column.
- List directories before files, each in alphabetical order, with a
  trailing `/` on each directory.
- In a literate repo, mark each entry that is tangled output, such as with
  "(tangled)", because a reader has to change the document that it comes
  from instead.
- A code block can't hold links, so the map names paths without linking
  them, unlike the rest of the docs.
- The box-drawing characters are the one exception to ASCII only (see
  "Voice").

### Architecture

Start with the words that the rest of the doc uses, such as the project's
core nouns and verbs, each defined in a sentence or two before any piece or
flow needs it. Then the main pieces, what each is responsible for (linked
to its code), and how they depend on each other. Then one flow for each
main thing that users do with the project, each a numbered path through
those pieces. Diagram: one graph of the pieces and their dependencies,
plus one copy per flow with that flow's edges numbered and highlighted.

### Data and state

Say what an entity is in this project, and whether the doc lists all of
them or only the main ones, with a link to where the rest are. Then the
main entities and how they relate.

Then where state lives. Name each kind of state first, by what it means to
the project, and then where it's stored, such as a database, files,
memory, or a cache. Group the entries by who can see them, such as shared
with others, local to the machine, or only in memory. Say which piece owns
and changes each part, and the lifecycle of anything with one. Where the
project stores its state in something that has a general meaning, such as
Git commits or refs of its own, say how its use differs from the usual one.

Diagrams: the entities and their relations, split as "Diagrams" says, a
figure of which store holds each kind of state, and a state machine for
each entity whose lifecycle matters. Each state in the machine says where
the entity lives while it's in that state.

### Conventions

The recurring idioms and patterns, such as error handling, how modules are
laid out, naming, and design patterns like observers or builders. Give each
a sentence on when to use it and a link to a canonical example to copy. If
the code is moving from one pattern to another, say which one new code
should use. It can also cover language-specific matters, such as the style
guide that the code follows for each language, and where it departs from
it.

### Architectural decisions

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

In Org, end the Status line with `\n`, or Lilac weaves the two lines as
one. In ldoc, put a blank line between them, because it has no line breaks.

Keep an index of all ADRs with their statuses, titled "Architectural
decisions". ADRs grow instead of being rewritten: once accepted, an ADR's
body doesn't change, and a reversed decision gets a new ADR that
supersedes the old one. The exception is a change that refines the
decision without reversing it, such as a new special case. Make that change
in the same ADR, which keeps its number and status. Then tell the user
which accepted ADR you changed, and how, because no change of status shows
it. Add new ADRs as Proposed. Only the user accepts them.

If the repo has design docs, link the ADR index and the design docs' index
to each other, because an ADR often records what a design doc decided, and
a reader of either should find the other. The design docs' index isn't a
living doc, but the link has to go there.

### Invariants and sharp edges

An invariant is a promise that the project makes to its users, such as
the Linux kernel's "never break userspace". Many pieces of code keep it
together, so a change can break it without failing any one test. Breaking
one hurts users, not just a test. Start the doc by saying so, and keep the
list to a handful.

For each invariant, say what we promise, why, and how the code keeps it.
Under it, list the rules that keep it, each linked to the code that
upholds it, and to the test that checks it if there is one. A rule that one
test pins down belongs in the doc only as evidence under an invariant. If
it supports none, leave it out, because its test already records it.

Mark each invariant, or rule under one, that no test checks as unchecked.
If the repo keeps a list of TODOs, such as a plan doc, add one for each
unchecked item, in a commit of its own. Say what a test would have to set
up, and link to the invariant.

Then the sharp edges: the non-obvious traps, such as an initialization
order that matters or code that looks dead but is loaded dynamically. Link
each one to the code that has it.

Performance targets are invariants too, such as how long the test suite may
take in CI, how many milliseconds a frame may take to render, or how long a
server waits before timing out. Link each to the benchmark or check that
measures it.

### Glossary

Domain terms, in alphabetical order, each with a one-sentence definition and
a link to the identifier that implements it. Note where the code's name
differs from the domain's.

## Diagrams

Draw diagrams in the diagram language that the repo already uses,
otherwise Graphviz DOT. Show each one as a rendered figure, with its source
next to it.

- Keep the source in the doc, so that a refresh changes it along with the
  prose. In a literate repo, tangle it to a file, such as
  `image/<name>.dot`, from a collapsed block just below the figure.
  Elsewhere, put it in a collapsed `<details>` block below the figure.
- Render it to SVG with the repo's build, and commit the SVG, so that the
  figure shows on the forge and in an editor without a build. If the build
  can't render diagrams yet, add a rule for it in a commit of its own,
  before the docs.
- Give each figure a caption that says what it shows.
- Keep each diagram to about five nodes. If it needs more, split it at a
  node that both parts share, and say before each part which part of the
  whole it shows. A reader takes in a small figure at a glance, but has to
  trace a big one edge by edge.
- Name nodes as the code names them. Label each edge so that it reads as a
  sentence with its two nodes, such as "Log holds 0 or more Action".
- Draw people in a shape of their own, such as ovals, with boxes for the
  system and its pieces.
- Keep the renderer's default font. A browser shows an SVG as an image,
  which can't use the site's web fonts, so a named font falls back to
  whatever the reader's machine has.

## Writing the prose

Write each claim the way you would explain that part of the code to a
colleague who is reviewing a change to it. They know the basics of the
language, but not its finer points, and not this code. They come to the doc
to check whether the change breaks something. Most of them jump straight to
one section, or to one entry, so each entry has to make sense on its own.

The most common failure is prose that is correct but too dense. It packs every
fact into as few words as possible, by stacking clauses, parentheticals, and
compound nouns into one sentence. The reader then has to unpack it, often by
reading it twice. Spend the words instead. Three easy sentences are better than
one hard one.

These rules are for the claims that you write or rewrite. They are not a
reason to reword a claim that is still true, because a refresh keeps its diff
small (see "Refreshing the docs").

### Claims

- Make one claim per sentence, with its own link, so that a refresh can
  check it, and change it, without touching its neighbors.
- Say why it matters. For an invariant or a sharp edge, name what goes wrong
  if someone breaks it: "We never log a session ID, because anyone who can
  read the log could take over that session." For a convention, say when to
  use it.
- Give each qualifier its reason too. "Never pushed", "without a worktree",
  or "kept in a cache" each make the reader ask why, so say why, or leave
  the qualifier out.
- Define each term the first time a doc uses it, in a sentence or with a
  link to the glossary. That includes a general word that the project uses
  in its own way, such as "commit" for a commit in its own storage, and a
  word that means two things, such as "base".
- Explain a feature of the language or a library in a sentence the first
  time a claim leans on it, such as how a Rust crate's binary differs from
  its library.
- Don't invent a phrase for something that already has a name. Use the
  usual term, or the code's name with a sentence that explains it, such as
  "context entry" for `Entry::Context`, not "extra context".
- Name things the way the code does, and use a term from the glossary the
  same way every time. Don't switch to a synonym for variety, because a
  reader will take it for a different thing.
- Describe the code as it is, in the present tense. Don't write "now", "no
  longer", "new", or "currently". The story of a change belongs in its
  commit message or design doc.
- State only what you've checked in the code. Don't hedge a claim to cover
  for not checking it. Read the code, or leave the claim out.
- Show a flow as a numbered path through the pieces, with one step per item,
  and say why a step is there if a reader wouldn't guess it.

### Voice

- Write "we" for the people who work on the project, and "you" for the
  reader.
- Be plain. These docs are for looking things up, so keep the relaxed asides
  of a commit message or a design doc out of them.
- Never make up the user's opinions, feelings, or stories. A candid aside must
  come from what the user said or what happened in the session.
- Use American spelling, and ASCII only, apart from the lines of the map in
  the overview. Where you'd reach for a dash, use a full stop, a colon, or
  parentheses (or `---` in Org, but not in ldoc).

### Sentences

Read each sentence once, at normal speed, and check that it parses on that
first pass.

- Prefer several short sentences to one long sentence with many clauses.
- Use at most one parenthetical per sentence, and never put one inside another.
  Give a second aside its own sentence.
- Keep "that" or "which" before a relative clause: "the blocks that we
  expand", not "the blocks we expand". Use at most one relative clause per
  sentence, and never nest them.
- Give every verb a subject that really does it. In "The parser skips the line
  and warns the user", the parser doesn't warn anyone, we do.
- Don't end a sentence with a trailing "-ing" clause ("..., leaving the cache
  stale"). Give it its own subject and its own sentence.
- Unpack stacked jargon into a plain description: "the list of cells after we
  remove the hidden blocks", not "the post-hidden-block-removal cell list".

Don't overcorrect, though:

- Keep a pronoun whose referent is clear, instead of repeating a long noun.
- Keep a real sequence of steps with one subject in one sentence.
- Don't add connectives such as "As a result" or "Therefore" that the logic
  didn't need.

### Prose or lists

Most entries are a sentence or two under a heading or a list item, so lists
are more common here than in other prose. Use them for entries that the
reader meets separately, such as invariants, terms, or the steps of a flow.

- Introduce a list inside a section with a sentence that says something
  ("Each request goes through three pieces:"), not with a label such as
  "Steps:".
- Make each item a sentence or a clause, not a fragment.
- Don't break an explanation into a list just to make it look organized. If the
  items lean on each other with "because", "so", or "then", write them as
  prose.

### What to cut

- Detail that a reviewer wouldn't need in order to notice a broken change.
  Leave it to the code.
- Restating the code that a claim links to. Say what the reader can't see
  in it: its reason, the case it handles, or the trap it hides.
- History, and plans for the code.

When a draft runs long, cut whole thoughts that don't help. Don't cut the words
that connect the thoughts that do. Never shorten a sentence by dropping its
"because", its subject, or its example.

### Examples

These examples leave out the links that real entries would have.

Too dense. This entry is made up, to show the failure:

```markdown
- Session IDs: 128-bit, CSPRNG (`new_session_id`); never logged raw
  (`redact` in `log_request`, not `log_error`).
```

The same entry, written so that a reader can follow it:

```markdown
- A session ID is 128 random bits from the system's secure random number
  generator (`new_session_id`), because anyone who can guess one can take
  over that session.
- We never log a session ID as it is, for the same reason. `log_request`
  passes it through `redact`, but `log_error` doesn't, so an error message
  must never include one.
```

A flow, adapted from Lilac's own documents, where each step is one item
and the step that a reader might not expect says why it's there:

```markdown
Tangling has three steps:

1) Find every block that has a `:tangle` header. We call these *root
   blocks*.
2) Expand the Noweb references in each root block, until none are left.
3) Write each file to disk, but only if it differs from what's on the disk
   already. Otherwise its modification time would change, and Make, which
   uses those times to decide what to rebuild, would rebuild it for nothing.
```

## Creating the docs

When a doc doesn't exist yet, read the code and write it from scratch, with
the target as its `Freshness` commit (see "When to refresh"). If the
user asks for the docs at another time, use the commit that they name,
which must be on the remote. Read the design docs too: they
explain decisions that the code can't. Write the docs in the order above,
since each later one leans on the pieces that the architecture names. Write
the index of `living/` along with the overview, and add each doc's entry to
it with the doc. Show the user each doc before committing it.

## Refreshing the docs

1. **Find the range.** For each doc, take its `Freshness` SHA as the old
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
   may have missed one. An `invariants` line may say that a promise still
   holds. That's nothing to fix, but check its reason in step 4.

   Then add to each doc every commit that touched a file it links to,
   whatever the message says, because the claim behind the link may no
   longer hold. The check script lists them, from each doc's `Freshness`
   commit to the target:

       ~/.claude/skills/fresh-living-docs/check-docs.bb --target <target> --touched <doc>...

   It skips links to blocks, which are Org `id:` links and ldoc's `<# ... #>`
   links, and prints a note that counts them. So in a literate repo, find the
   commits that changed each linked block yourself, in Org or in ldoc:

       git log -s -L '/^#+name: <block>$/,/^#+end_src/:<file>.org' <old>..<new>
       git log -s -L '/^\.code .*name=<chunk>\( \|$\)/,/^\.end code/:<file>.ldoc' <old>..<new>

   The overview's map has no links either. Add to the overview every commit
   that adds, deletes, or renames a top-level path or one that the map
   lists:

       git log --name-status --diff-filter=ADR <old>..<new>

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
   what it should now say that it doesn't: a new directory for the map, a
   new piece or dependency, a new entity or kind of state, a new pattern, a
   new architectural decision, a new invariant or trap, a new term. Add only
   what clears the bar under "The seven docs", and read the code before
   writing about it.

7. **Redraw the diagrams.** Change only the nodes and edges that changed.
   Keep the existing order of nodes and edges in the source, so that the
   diagram's diff shows only real changes. Render each changed diagram
   again, and split one that grew past the limit in "Diagrams".

8. **Propose ADRs.** For each architectural decision made in the range that
   no ADR records, whether a design doc or a commit made it, add a Proposed
   ADR. Link it to the design doc, if one led to it. If the decision only
   refines one that an ADR already records, update that ADR instead.

9. **Bump every `Freshness` line** to the new commit and its date.

10. **Run the check script** on the docs, from the repo's root:

        ~/.claude/skills/fresh-living-docs/check-docs.bb --target <target> <doc>...

    It reports each `Freshness` line that is missing, names a commit that
    isn't on the remote or in the target's history, or has the wrong date,
    and each link that isn't
    pinned to its doc's SHA, names a missing file, or points past the end of
    one. Fix what it reports. It skips links to blocks (Org `id:` links and
    ldoc's `<# ... #>` links), which the build checks.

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
