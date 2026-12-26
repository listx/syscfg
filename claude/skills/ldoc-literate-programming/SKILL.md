---
name: ldoc-literate-programming
description: >-
  Work on literate programs written with ldoc, the successor to Lilac, which
  has its own syntax instead of Org's. Use this whenever a repo contains an
  ldoc.toml or *.ldoc files, or when the user mentions ldoc, or asks to start a
  new literate program without naming a tool. Make sure to use this skill before
  editing any source file that might be generated from an .ldoc document, even
  if the user just says "fix this bug in foo.c" and never mentions ldoc. For Org
  files with a Lilac.toml, use lilac-literate-programming instead.
---

# ldoc literate programming

In an ldoc project the `.ldoc` documents are the source of truth. Source files
like `src/foo.c` are *tangled* (extracted) output, and the HTML site is *woven*
output. Never edit those by hand.

ldoc's syntax is its own. It is not Org and not Markdown, and **ldoc doesn't
warn about markup from either**: `#+begin_src`, `[[link]]`, `~code~`, `**bold**`,
```` ``` ````, `1)` lists, and pipe tables outside of `.table` all pass
`ldoc check`, and then show up on the page as plain text. So a clean check
doesn't mean that the markup is right.

ldoc is unreleased (0.1.0 at time of writing) and may change. When unsure, read
its own documents in `~/prog/lilac-ng`, if that directory exists:
`ldoc-manual.ldoc` for using it, and `ldoc-grammar.ldoc` for the exact syntax,
with a tested example for each rule. Don't copy syntax from `ldoc-design.ldoc`,
which has some older forms.

## First: detect and orient

1. Look for `ldoc.toml` at the project root, and read the `Makefile`, if any, to
   learn the project's real build commands.
2. Find `ldoc`: use what the Makefile uses, or else the `ldoc` on `PATH`. If
   there is neither, ask the user. Don't tangle by hand instead.
3. Before editing any code file, find out whether it is tangled. Run
   `ldoc where path/to/file:LINE`, which names the document and line, or search
   the documents for `file=path/to/file`. If it is tangled, edit the chunk.
4. Read the surrounding prose and the neighboring chunks before changing
   anything. The prose is part of the program.

## Commands

| Command | What it does |
|---|---|
| `ldoc fmt [FILE...]` | Adds missing IDs, and tidies spaces and blank lines |
| `ldoc check [FILE...]` | Reports all mistakes, and writes nothing |
| `ldoc tangle` | Writes the source files |
| `ldoc weave` | Writes the site |
| `ldoc serve` | Shows the site locally, and updates it on every save |
| `ldoc where FILE:LINE` | Says which chunk a tangled line comes from |
| `ldoc map` | Filters compiler output, to name lines in the documents |
| `ldoc lint` | Reads file names, and prints those that no chunk makes |
| `ldoc outline FILE` | Prints how ldoc reads a document |

- They work from any directory of the project. An error stops `tangle` and
  `weave` before they write anything, but a warning doesn't.
- `fmt` skips a document that has a syntax error, so fix that first. It never
  joins or splits lines of prose. `ldoc fmt --check` only reports.
- Compiler messages name lines in tangled files. Send them through
  `ldoc map`, as in `make 2>&1 | ldoc map`, to get the lines to edit.
- For lint, use `git ls-files -- ':!*.ldoc' | ldoc lint`, plus any exclusions
  that the project's Makefile has. It exits with 1 if it finds any.
- After writing a lot of markup, run `ldoc outline` and check that links, lists,
  and chunks show up as such, and not as `text`.

### Don't lose work

`ldoc tangle` refuses to write anything if a tangled file changed after ldoc
wrote it, or if ldoc didn't write it in the first place. The message ends by
suggesting `--force`. Someone may have edited that file on purpose, so don't
force it right away:

1. Look at what differs, for example with `git diff`.
2. Carry anything worth keeping back into the document. `ldoc where` finds the
   place.
3. Only then run `ldoc tangle --force`. If you can't tell whether a change
   matters, ask the user.

ldoc keeps its records in `.ldoc/`. Don't edit, delete, or commit that directory:
without it, ldoc no longer knows which files it wrote. If a chunk loses its
`file=` or gets another path, the next tangle deletes the old file.

## Syntax

### Documents and headings

```
= The title of the document
.id 15FwATEH9KgY3hyNEw7jmt
.alias parser 7Hq2pXw9LmA4cE6tR0zK1s

An introduction.

== A section
.id 3fK9aLm2QxZ8vR1tB7nYc0
```

- A document has exactly one title (`=`), and it comes first. Sections start at
  `==`, and a level can't be skipped on the way down.
- **Never make up an ID.** Write the heading without one, and run `ldoc fmt`.
  Don't change or copy existing IDs, because links depend on them.
- `.alias NAME ID` stands under the title's ID. It gives another document a
  short name, which only works in this document. Name it after the target's
  file.

### Text

- Start a new line for every sentence. Line breaks inside of a paragraph mean
  nothing, and this way a diff shows which sentences changed.
- Inline markup is `` `code` ``, `<#b bold #>`, `<#i italic #>`, and
  `<#fn NAME #>` for a footnote. Use `<#code ... #>` only for code that holds a
  backtick.
- An element, link, or code span must end on the line where it starts.
- To put one element inside of another, give the outer one more `#` signs:
  `<##b see <# ::greet #> ##>`.
- Put a backslash in front of a literal `<#`, backtick, or backslash in prose.
  A backslash in front of a letter is an error. Inside of code spans, `<#` and
  backslashes are literal.
- A line of prose that starts with a dot and a small letter is read as a
  directive, so put a backslash in front, or reword it: `\.gitignore is ...`.
- A line that starts with `;` begins a comment, up to the next blank line.

### Chunks

A chunk is a named unit of code with prose around it:

```
.code sh name=main file=greet.sh mode=755
#!/bin/sh
<<f:greet>>
.end code

.code sh name=f:greet
echo "Hello!" # (ref:hello)
.end code
```

- The first word after `.code` is always the language. Use `txt` if there is
  none.
- `name=` names a chunk. Give one to every chunk that belongs to the program.
  A name must be unique in its document. Put a value that has a space in double
  quotes.
- `file=` makes a *root chunk*, which becomes a file. The path starts at the
  project's directory. All other chunks reach a file only through references.
- `mode=755` makes the file executable. Write the shebang as the chunk's first
  line.
- `collapsed` folds a chunk on the page, and `hidden` leaves it out.
- `refs=off` turns off references and line labels, for code that holds a literal
  `<<name>>` or `(ref:name)`. If the code has a line `.end code`, use
  `end=SAMPLE` and close the chunk with `.end SAMPLE`.
- A list can't hold a chunk, a table, or another environment.

`<<name>>` stands for a chunk of the same document, and `<<alias::name>>` for one
of another document.

- Whatever comes before a reference on its line, such as indentation, is put in
  front of every line of the chunk.
- References on lines of their own that follow each other get a blank line
  between them in the output. So write them on adjacent lines, without a blank
  line. `pad=off` on the chunk turns this off.
- Chunks can't use each other in a circle.

### Links

| Target | Leads to |
|---|---|
| `<# ::f:greet #>` | Something with a name in this document |
| `<# parser::f:cell #>` | Something with a name in the document with that alias |
| `<# parser #>` | The document with that alias |
| `<# 3fK9aLm2QxZ8vR1tB7nYc0 #>` | The heading or document with that ID |
| `<# ::hello #>` | The line of code with the label `(ref:hello)` |
| `<# file:LICENSE #>` | A file, seen from the directory of the document |
| `<# https://example.org #>` | A web page, which ldoc doesn't check |

- To set the text, add it after the target: `<# ::f:greet the greeting #>`.
  Without it, the link shows the title or name of its target, and stays right
  when that changes.
- If the target has a space in it, put it in braces: `<# {::root chunk} #>`.
- Link generously. Whenever you mention a chunk, a line of code, a heading, or
  another document, link to it instead of only naming it in backticks. ldoc
  checks these links, so renaming a target breaks the build instead of silently
  leaving the prose stale.
- To link to a new heading, first write the heading, then run `ldoc fmt`, and
  then use the ID that it wrote. Links to names can be written at any time.
- For a line label, put `(ref:NAME)` in a comment at the end of the line. The
  label is left out of the tangled file, but the comment character stays.

### Lists

```
  - An item.
    Its second sentence.

  - Another item.

      + A numbered item inside of it.
```

- The marker comes after exactly two spaces, and is `-` for bullets or `+` for
  numbers. There is a blank line between items. Everything else in an item lines
  up with its text.
- Get these details right, because a list with other markers or without the
  spaces turns into a paragraph, without any message.
- In a glossary, each item is `term :: meaning`, and links can use the term as a
  name. Either all items of a list have a `::` or none do, and two lists need a
  paragraph between them, or else they're a single list. Write `\::` if you mean
  the characters.

### Tables, figures, and the rest

```
.caption
How long each step takes.
.end caption
.table name=tbl:steps
| Step | Time |
|-
| Read | 20 ms |
.end table

.figure img/steps.svg name=fig:steps width=400
```

- A caption comes right before its table, figure, or chunk.
- `.note`, `.tip`, `.important`, `.warning`, `.caution`, `.aside`, and `.quote`
  make boxes, and end with `.end note` and so on.
- `.footnote NAME` ... `.end footnote` holds the text of a footnote.
- `.tabs`, `.fragment` and `.use`, `.math`, `.print glossary`, and `.draft` exist
  too. Look them up in the manual before using them.
- ldoc can't do citations or color code yet, and shows equations as TeX.

## Adding a document

1. Create the file with a title, and run `ldoc fmt` on it to get its ID.
2. If `ldoc.toml` has a `sources` list, make sure that it covers the file.
   Without that setting, ldoc finds every `.ldoc` file in the project.
3. Add its path to the `.contents` block of the `index.ldoc` in its directory.
   Otherwise the page isn't in the site's menu, and ldoc doesn't tell you. A
   subdirectory is listed as `name/`, and needs an `index.ldoc` of its own.

## Structure: how to lay out a *literate* change

The point of the format is explanation. When adding or changing code:

1. Introduce a chunk with brief prose before it, saying what problem it solves.
   Put detailed prose that names functions, variables, or other identifiers
   *after* the chunk, so that the reader has already seen the code.
2. Explain code in the prose, not in comments. Prose can link to things, and
   ldoc checks those links, but a comment goes stale silently. Keep a comment
   only where the code needs one, such as for a line label, a pragma, or a
   license header. Don't move existing comments out of code that you aren't
   otherwise changing.
3. Introduce code top-down. Start with a chunk that refers to its children, and
   then explain each child where the reader needs it, instead of following the
   order of the file.
4. Put one thing in each chunk: one function, one type, one constant, one test,
   or one section of a config file. A parent chunk that only holds references
   and the boilerplate around them, such as imports, still counts as one thing.
5. Keep chunks small enough that one short passage of prose can justify them.
   Long ones are fine if the code is repetitive, such as a list of exports.
6. Put tests next to the code that they test. Only the overall setup, such as
   the runner and shared fixtures, has a place of its own.
7. Follow the project's prefixes for names. ldoc's own documents use `f:`
   (function), `data:`, `type:`, `const:`, `module:`, `t:` (test), `ti:` (a
   test's input), `ex:` (example), `make:`, `tbl:`, and `fig:`.
8. Put overview or summary text right under the document's title, without a
   heading of its own such as "Overview". This differs from the rule for Lilac.

## Writing the prose

The prose is what makes a literate program worth reading, so give it the same
care as the code. Write it the way you would explain the code to a colleague
who knows the language but has never seen this program. Imagine sitting next
to them and walking them through it.

The most common failure is prose that is correct but too dense. It packs every
fact into as few words as possible, by stacking clauses, parentheticals, and
compound nouns into one sentence. The reader then has to unpack it, often by
reading it twice. Spend the words instead. Three easy sentences are better than
one hard one.

### Pace

- Give each paragraph one idea. Several short paragraphs read better than one
  long one.
- Say why, with an explicit "because", "so", or "This way". Don't hide a reason
  in a parenthetical or a trailing clause: "The third step only writes files if
  they're different from what's on the disk, because otherwise their
  modification timestamps would change."
- Define a new term in italics the first time you use it, and then use it
  consistently: "which we call <#i root chunks #>".
- Show what you mean with a small example, such as an input and what happens to
  it, or two values that look alike but behave differently. If a test
  demonstrates the behavior, link to it.
- Walk through a chunk in the order the reader meets it, one point at a time.
  Point at lines with their labels: "We add a shebang line at <# ::shebang #>".
  After a digression, say where you're going back to: "Going back to
  <# ::f:prepend-prefix #>, ...".
- Name the hard part: "The tricky part is ...". If a point is still hard after
  you've made it once, say it again in plainer words, starting with "In other
  words".
- Answer an objection that a reader is likely to raise: "It may sound a bit
  surprising to ...", or "You may think we could ... However, ...". Mention an
  alternative that was really considered, and say why it lost.
- Be honest about limits: "Currently there is only a light theme."

### Voice

- Write "we" for the people who work on the project, and "you" for the reader:
  "This manual is for people who want to use ldoc. If you want to know how it
  works, start with the design."
- Be relaxed and plain, in moderation: "This module is quite short", "OK, back
  to ...".
- Describe the code as it is now. The story of a change belongs in its commit
  message, so don't write "now", "no longer", or "previously" about the change
  you're making.
- Never make up the user's opinions, feelings, or stories. A candid aside must
  come from what the user said or what happened in the session.
- Use American spelling, and ASCII only. ldoc has no markup for dashes, and
  shows `--` as it is, so write a comma, parentheses, or a new sentence.
- Don't start a paragraph with a bold label such as "Why:" or "Note:". Write a
  sentence that says it instead: "Note that the map is empty at first." If
  something really has to stand out, use a box such as `.note`.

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

Most explanation is paragraphs. Use a list only for items that the reader meets
separately, such as the steps of an algorithm, a set of cases, or parallel
reasons.

- Introduce the list with a sentence that says something ("Tangling
  essentially boils down to the following:"), not with a label such as
  "Steps:".
- Make each item a sentence or a clause, not a fragment.
- Don't break an explanation into a list just to make it look organized. If the
  items lean on each other with "because", "so", or "then", write them as
  prose.

### What to cut

- Restating the code line by line. Explain what the reader can't see in the
  code: the reason for it, the case that it handles, or what would surprise
  them.
- Speculation about what the code might do later, unless it explains why the
  code is shaped the way it is now.

When a draft runs long, cut whole thoughts that don't help. Don't cut the words
that connect the thoughts that do. Never shorten a sentence by dropping its
"because", its subject, or its example.

### Checking a draft

1) Read each sentence once, at normal speed. Fix the ones that don't parse on
   that pass, using the rules under "Sentences".
2) Read each paragraph as someone who hasn't seen this code. If you'd have to
   reread it, unpack it: split the sentence, add the missing "because", or add
   an example.
3) Check that the prose around your change is still true.

### Examples

These are real passages from the documents of Lilac, rewritten in ldoc's syntax.

Too dense. This version is made up, to show the failure:

```
<# ::f:prefix-lines #> prefixes every line but the first (already prefixed by the outer chunk), splitting via `T.split` rather than `T.lines` to preserve trailing-newline info.
```

The real passage, which says the same thing so that a reader can follow it:

```
We need this function because given the text

.code txt refs=off
xx<<a>>
.end code

where `xx` is the prefix, we only want to give this prefix to the lines in `<<a>>` after the first line.
The first line of `<<a>>` already has the `xx` prefix, because it comes from the outer chunk.

Going back to <# ::f:prefix-lines #>, we use `T.intercalate` and `T.split`, to avoid losing any information about the exact locations of newlines.
If we used `T.lines`, we would lose information about whether the last line actually had a trailing newline, because `T.lines "a\nb"` and `T.lines "a\nb\n"` both give `["a", "b"]`.
For a demonstration of this lossy behavior, see <# ::t:prefix-lines the test case #> below.
```

A list of steps, followed by the reason for the step that a reader might not
expect:

```
Tangling essentially boils down to the following:

  + find all chunks that need to get tangled (they have a `file=` setting), which we call <#i root chunks #>,

  + for each of these chunks, expand any references in them until none are left, and finally

  + write the files to disk (but only for those files that are different from what we already have on disk).

The first two steps are the bare minimum required to feed source code to the computer.
The third step only writes files if they're different from what's on the disk, because otherwise their modification timestamps would change.
This is bad if we use a Makefile, because Make uses those timestamps to decide whether a rule needs to run again.
```

A design choice, with the alternative that lost:

```
This list-of-cells scheme is good for quickly making sense of the overall document structure in linear fashion, start to finish.
It also simplifies the data structure, because we just parse one cell after the other.
A tree of headings could be useful where we want to manipulate the tree, but we will never need to do that to weave the input into HTML (or any other format).
Hence our preference for arranging the cells as a list instead of a tree.
```

## Workflow checklist for a change

1. Find the chunk to change, with `ldoc where` or by searching for `file=`.
2. Edit the document. Update nearby prose so that it still tells the truth.
3. Run `ldoc fmt`, and then `ldoc check`. Look at warnings too: an unused chunk
   is often a reference that you forgot.
4. Run `ldoc tangle`, and then the project's own build and tests. Prefer the
   project's `make` targets if it has them.
5. Check `git status`: only the tangled files that you expect should have
   changed. Run lint as above if you added or removed files.
6. Commit the document together with its tangled files, but not `.ldoc/` or the
   site.

## Project configuration (`ldoc.toml`)

An empty file is enough. The settings are `name`, `site` (the site's directory,
`site` by default), `commits` (the address of a commit on the web, up to its
hash), `version`, and `sources` (a list of documents or directories). ldoc fails
for any other setting. If `ldoc.toml` is itself tangled, correct a mistake in it
in both places, because ldoc has to read it first.

## Setup (only if asked)

For a new project, create `ldoc.toml` and an `index.ldoc` with a title and a
`.contents` block, and leave `.ldoc/` and the site out of version control. Commit
the tangled files, so that others can build the program without ldoc. Don't
convert a project from Lilac to ldoc unless the user asks for it.

`ldoc` is normally installed in the user's Nix profile. There are no releases to
download yet, but `make release` in `~/prog/lilac-ng` builds one into
`build/release/`. If `ldoc` is missing or too old, ask the user before you
install a build. Don't run one from that directory instead, because each
release build deletes it first.
