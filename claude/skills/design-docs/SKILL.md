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
3. Keep an index in that directory (`index.md`, or `index.org` or `index.ldoc`
   in a literate repo) with a table of every design doc, newest first: its date, a link to
   it, and its status. Add a row for each new doc, and update the status
   there whenever it changes in the doc.
4. In a literate repo, write the doc in the repo's own format instead. With a
   `Lilac.toml`, that's Org, and the `lilac-literate-programming` skill
   applies. With an `ldoc.toml`, it's ldoc, and the
   `ldoc-literate-programming` skill applies. The doc tangles no code; it
   only gets woven. Don't list it in the `index` block of
   `design/index.org`, or in the `.contents` of `design/index.ldoc`, which
   holds only the template: design docs are historical, so they stay out of
   the site contents, and the table is how readers find them.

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
- In a literate repo, link to the block or chunk instead, so that the build
  checks the link. Write `[[id:<doc-id>::<block-name>][<block-name>]]` in
  Org, or `<# <alias>::<chunk-name> #>` in ldoc. Still record the `Base`.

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
**Q<n>:**. Don't leave a place for the answer in the doc. Number the questions
from 1 within each doc, and never reuse a number.

When you publish the doc as a ddx series, open a thread on each question, as
the `ddx-series` skill says under "Asking open questions". The user answers in
the thread. In a repo that doesn't use ddx, list the open questions in your
reply to the user instead.

Once a question is answered, fold the answer into the surrounding prose and
remove the question.

## Diagrams

Draw a diagram only where structure changes: which pieces exist and what
depends on what, or how state moves. Write it as source in a fenced code
block, so that it diffs like text. Use the diagram language the repo already
uses (Mermaid, D2, PlantUML); otherwise use Graphviz DOT. Keep each diagram
under about a dozen nodes, and name nodes the same way the code does.

## Drafting it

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

## Writing the prose

Write the doc the way you would explain the problem and its solution to a
colleague who knows the language but has never worked on this part of the
code. A reviewer has to judge the design from the doc alone, so the doc has
to carry them from what exists today to what we propose, one step at a time.

The most common failure is prose that is correct but too dense. It packs every
fact into as few words as possible, by stacking clauses, parentheticals, and
compound nouns into one sentence. The reader then has to unpack it, often by
reading it twice. Spend the words instead. Three easy sentences are better than
one hard one.

If that makes the doc too long, cut background, not the explanation.

### Showing

- Show before you generalize. Open the Background with a small, concrete
  example of how things work today, such as an input and what the code makes
  of it. Then show the example that breaks, and point to a real instance of
  it in the code or the docs.
- Show the same example under the old design and the new one, so that the
  reader can compare them. Give an example a name if you'll refer back to it.
- Show valid and invalid inputs side by side, with the reason inline:
  "(invalid because 'x' started above without a glossary term)".
- Show a proposed data type as code. If it nests, annotate what each layer
  means, with a small ASCII sketch under it.
- Use a table to map one set of things onto another, such as HTML elements
  onto the new markers. Include the rows that need nothing, and say why.

### Pace

- Give each paragraph one idea. Several short paragraphs read better than one
  long one.
- Say the problem from the point of view of whoever it hurts, such as the
  reader of the output, or the user of a command: "they have to manually
  search for the line label link in the text." Then say why it matters, in
  one plain sentence.
- Name each constraint as a short rule in its heading, such as "Keep IDs
  unique", and explain it in the body. In the Solution Design, say which part
  of the design satisfies it, and link to it.
- Name a new idea when you introduce it, in italics, and then use the name
  consistently: "Let's call this the *uniformity* rule." If it resembles
  something the code already does, say so: "It's similar to the rule we
  already have about ..."
- Say what a rule is for: "The point of this rule is to ..."
- Sketch the implementation in prose, in the order the code would run:
  "Whenever we enter a new level, we can ... Then when we parse the next cell,
  ..." Link to the functions and types it touches.
- Answer an objection that a reader is likely to raise, and name the hard
  part: "The tricky part is ...". If a point is still hard after you've made
  it once, say it again in plainer words, starting with "In other words".

### Alternatives

- Name each alternative in its heading by what it does: "Use LCI pairs to
  record glossary group ranges", not "Option B".
- Describe it as if you were going to build it: what it is, a sketch of the
  code if that helps, and what's good about it. Then turn with "However," to
  the concrete case that breaks it, with an example if you can show one.
- End with an explicit verdict: "so this approach has been rejected." If it
  lost to a principle, name the principle: "Keeping state during weaving is
  an anti-pattern".
- If several smaller concerns add up, list them, and end with "For these
  reasons, ...".

### Voice

- Write "we" for the people who work on the project. Write what we propose
  as what we can do or want to do: "We can use ...", "we'd have to remember
  some state at each level", "What we want is ...".
- Describe the code at the doc's base in the present tense, with "currently"
  where it helps. The doc is a snapshot, so this stays true.
- Be relaxed and plain, in moderation: "Simply put", "(well, force)". Say
  plainly what the project values, if the problem goes against it: "Mystery is
  the opposite of what we want from Literate Programming!"
- Never make up the user's opinions, feelings, or stories. A candid aside must
  come from what the user said or what happened in the session.
- Be honest about uncertainty, but only where it's real: "It may be the case
  that ...", "It would be nice to ...". In Future work, say how an unrelated
  idea came up: "This idea was discovered in the process of writing this
  design."
- Use American spelling, and ASCII only. Where you'd reach for a dash, use a
  full stop, a colon, or parentheses (or `---` in Org, but not in ldoc).
- Use bold at most once per section, for the phrase that carries its main
  point. Don't start a paragraph with a bold label such as "**Why:**" or
  "**Note:**", except for the questions under "Open questions".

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

Most of a design doc is paragraphs. Use a list only for items that the reader
meets separately, such as use cases, the pieces of new data, or the concerns
that sink an alternative.

- Introduce the list with a sentence that says something ("We just need to
  record two new bits of information:"), not with a label such as "Changes:".
- Make each item a sentence or a clause, not a fragment.
- Don't break an explanation into a list just to make it look organized. If the
  items lean on each other with "because", "so", or "then", write them as
  prose.

### What to cut

- Background that the reader doesn't need to follow the Problem or the
  Solution Design.
- Restating code that the doc links to. Say what the reader can't see in it:
  why it's that way, the case it handles, or what's wrong with it.
- Detail that only matters once the code is written, such as every function
  that will gain a parameter.

When a draft runs long, cut whole thoughts that don't help. Don't cut the words
that connect the thoughts that do. Never shorten a sentence by dropping its
"because", its subject, or its example.

### Checking a draft

1) Read each sentence once, at normal speed. Fix the ones that don't parse on
   that pass, using the rules under "Sentences".
2) Read the doc as a reviewer who hasn't seen this code. Check that each
   section shows an example before it generalizes, and that each alternative
   ends with why it lost.
3) Check that every claim about the existing code has a permalink.

### Examples

These are real passages from Lilac's design docs, converted from Org to
Markdown and lightly edited to follow the rules above. Each one shows
something different.

Too dense. This version is made up, to show the failure:

```markdown
## Alternatives considered

- `size` field on `GlossaryTerm`: avoids changing `OrgDoc.glossary` but
  forces stateful weaving (anti-pattern). Rejected.
```

The real passage, which says the same thing so that a reader can follow it:

````markdown
### Include a `size` field for the `GlossaryTerm` type

Add a `size` field to encode how many cells (that follow) are part of the
definition of the glossary term:

```haskell
data GlossaryTerm = GlossaryTerm
  { term :: Prose,
    definition :: Prose,
    size :: Int
  }
```

Here the `size` is just the total number of extra cells that come after the
initial paragraph cell. Now we don't have to change `OrgDoc.glossary`,
because that can continue to store the starting cell index. Once we have
that, we can do a lookup inside the `GlossaryTerm` to figure out its `size`.
Now we have enough information to grab all glossary terms and their
definitions, even if their definitions go beyond just the required
paragraph.

One big downside now, though, is that the weaving would have to be
stateful. That's because after we go past the first `GlossaryTerm` cell, we
still have to know whether we've finished with the glossary or not. (We need
to know when to put in a raw `</div>` to enclose a single glossary term.) We
have to keep a running counter and figure out when we've hit the `size`, in
order to know that we're at the end of the glossary term definition.

Keeping state during weaving is an anti-pattern, because weaving shouldn't
need to be stateful. So this approach has been rejected.
````

A Background that shows how things work today, then the example that breaks:

````markdown
## Background

Org mode allows defining glossary terms with the `::` syntax in list
elements, like this:

```org
- a :: 1

- b :: 2
```

Lilac parses the above as a mixture of `ListMarker` cells and
`GlossaryTerm` cells. However, consider the example below:

```org
- a :: 1

  Foo

- b :: 2
```

The "Foo" paragraph will not be part of the `a` glossary term, because
currently we only allow a glossary term to be defined with just one
paragraph. For example, see the "offsets" glossary term in the Archives
document, which uses two paragraphs. Currently the second paragraph is left
out of the glossary definition.
````

A Problem, from the point of view of the reader it hurts:

```markdown
## Problem

Line labels, backlinks, and footnotes are all unidirectional, when in
practice they should be bidirectional, so that you can start from either
end of the link. The lack of bidirectionality currently makes some links a
bit mysterious for the reader. Mystery is the opposite of what we want from
Literate Programming!
```

A new rule, with a name, valid and invalid inputs, what it's for, and a
sketch of the implementation:

````markdown
### Uniformity of list items that define glossary terms

We can have a rule that says if a list level begins without a glossary
term, no glossary terms are allowed at that same level for the remainder of
that level. Conversely, if the list level begins with a glossary term, all
subsequent items at that level must be glossary terms.

```
- x

- a :: 1 (invalid because 'x' started above without a glossary term)
```

```
- a

    - x :: 0

    - y :: 1 (OK because this is in its own level)
```

Let's call this the *uniformity* rule. It's similar to the rule we already
have about not mixing ordered and unordered lists at the same level. The
point of this rule is to encourage (well, force) the user to adopt a
uniform style.

In terms of implementation, we'd have to remember some state at each level.
Whenever we enter a new level (in `listItemNester`), we can mark it as
`Nothing`, which means undecided. Then when we parse the next cell, if it's
a glossary term we can set it to `Just True` to mean "glossary only", and
if it's anything else we can set it to `Just False`. This state can be a
single field in the existing `Level` type. Then whenever we create a new
list item at the same level, we can check whether the level expects the
item to start with a glossary term.
````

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
