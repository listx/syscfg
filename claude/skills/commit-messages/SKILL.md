---
name: commit-messages
description: Rules for writing commit messages and splitting work into small
  commits. Use this whenever writing or rewording a commit message or change
  description, with either Git (`git commit`, `git commit --amend`) or Jujutsu
  (`jj commit`, `jj describe`, `jj squash -m`), or when deciding how to split a
  change into commits, even if the user just says "commit this" or "describe
  this change".
---

# Commit messages

These rules apply to both Git and Jujutsu. If a repo documents its own commit
conventions, follow those instead, but still apply the `Co-Authored-by` rule
under "Trailers".

## Splitting work into commits

Make each commit one small step that passes the repo's checks on its own.
Commit each step as soon as it's done, instead of saving them all up for the
end.

- Separate a refactor from the change in behavior it prepares for. For example,
  moving code into a new function is one commit, and fixing a bug in it is the
  next.
- Separate independent changes, even ones made for the same request. A new
  hotkey and a new idle timeout that run the same action are two commits.
- Keep a change together with its own tests and documentation, and in a
  literate program, the change to the document together with its regenerated
  tangled files.
- Don't split off a step that breaks the build, or one too small to explain on
  its own, such as a typo fix in code that the same series adds.
- Run the repo's checks (build, lint, tests) before each commit, not just
  before the last.

In Jujutsu, run `jj commit -m` after each step, which leaves a new empty
working-copy change for the next one. Don't use interactive commands, such as
`jj split` without paths, `jj commit -i`, or `jj squash -i`. If a finished
change needs splitting after all, `jj split -m <message> <paths>` splits it at
file boundaries without a prompt. To fix an earlier unpushed step in the same
series, make the fix in the working copy and move it there with
`jj squash --into <change> <paths>`.

## Title

- Use the format `<area>: <action>`. The area is the component being changed,
  and the action says what the change does to it, in the imperative mood.
- Use the area names the repo's history already uses (`git log --format=%s`).
  A function works as an area too, like `skip_prefix():`, and two areas can
  share a title, like `jjui and tig:`.
- Write the action in lowercase, but keep the case of names, acronyms, and
  identifiers.
- Aim for 50 characters. Go longer only when a shorter title would be vague.
- Name what the change does, not the work of making it:
  `archive subcommand: check for cycles`, not
  `archive subcommand: work on cycle detection`.
- If a change grows to do something the title doesn't name, rewrite the title
  instead of explaining the difference in the body.

## Body

Write the body the way you would explain the change to a colleague who knows
the repo but didn't watch this work. Wrap it at 72 characters.

A good draft is one that the user would accept with light edits. It won't match
what they would have written word for word, and it doesn't need to.

### Length

- Omit the body only when the title alone makes the reason obvious.
- Aim for about 30 to 80 words for a small fix or tweak.
- Aim for about 80 to 200 words for a feature, a refactor, or a bug whose cause
  the reader wouldn't guess.
- Go longer when the change needs it, such as for an investigation or for
  several separate cases. These numbers are guidelines, not limits.

Length follows how much the reader can't get from the diff, not the size of the
diff. A one-line fix for a subtle bug can need 200 words, and a 500-line rename
can need two sentences.

A first draft usually runs long. Cut it by deleting whole thoughts that don't
earn their place, not by squeezing each sentence shorter.

### Opening

Pick the shape of the first paragraph by the kind of change.

- A fix: describe what the code does now and what's wrong with it. Give the
  action in its own short paragraph after that. Don't lead with the fix.
- A subtle bug: give the symptom first, with the exact error or a short way to
  reproduce it. Then give the cause ("The problem is that ..."), then the fix
  ("We can fix this by ..."), and then anything else the fix affects ("Note
  that ...", "This also fixes ...").
- Something new: start from the need, such as what we couldn't do before
  ("Previously, all blocks could only have raw text or Noweb links."), or from
  what the change makes possible ("This way, we can ..."). Then give the
  action ("Add support for rich blocks, which ...").
- A new case for existing code: "Teach <thing> to <handle the case>".
- Groundwork for a later commit: say what it prepares for ("This function will
  soon call X, so it needs to ...", "As the first step of untangling ...").
- A removal: say why the code no longer earns its place, such as the commit
  that made it dead.

Whatever the shape, state the action explicitly, in the imperative mood ("Add
...", or "Let's ..."), and in more detail than the title. Use past or present
tense to describe existing behavior.

Give each smaller change that rides along its own short paragraph, starting
with "Also" (or "Lastly" for the final one). Don't pad these out: "Also make the
vendoring scripts executable, because the Makefile expects it."

### Voice

- Write "we" for the people who work on the repo: "we forgot to change the
  color for tmux", "We will handle weaving in the next commit."
- Be relaxed and candid, in moderation: "Interestingly", "Sadly", "It turns
  out that", "for whatever reason".
- Admit what you don't know, but hedge only where the doubt is real: "It's
  unclear when this started happening (or if it was always the case)."
- Be honest about how much the change matters: "Neither bug is a big deal for
  a test helper", "There should be no functional change."
- Never make up the user's opinions, feelings, or stories, such as "we never
  liked this" or "we were too lazy to fix it". A candid aside must come from
  what happened in the session or what the user said.
- Use American spelling, and ASCII only: no Unicode arrows, curly quotes, or
  dashes used as punctuation. Where you'd reach for a dash, use a full stop or
  parentheses. Quoted text stays exactly as it was.
- Mark identifiers, options, and short literal strings with double quotes or
  backticks, whichever the repo's history uses. Write functions with
  parentheses, like find_invalid_utf8().

### Sentences

Tightly packed prose is hard to read even when it's correct. Read each sentence
once, at normal speed, and check that it parses on that first pass.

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

Most bodies are one to four short paragraphs of prose. Use a numbered list only
for items that the reader meets separately, such as several fixes in one
change, a set of cases, steps to follow, or parallel reasons.

- Introduce the list with a sentence that says something ("This incidentally
  fixes two small bugs:"), not with a label such as "Changes:".
- Indent each item by 2 spaces, number it like `1)`, and put a blank line
  between items. Indent wrapped lines to line up with the item's text.
- Never list the files that the change touched.

### Showing

- Quote the exact error, warning, or documentation text, and let the sentence
  continue around it ("This avoids the warning", the quoted warning, then
  "which we get from ..."). Format it as machine-generated text (see below).
- Where a change alters behavior, show it with an example, such as output
  before and after, or the input that used to break.
- For a bug, give a way to reproduce it if there's a short one. For a change
  made for speed, give the measurement.
- If a reader would expect a test and there isn't one, say why.
- Put URLs in numbered references at the end of the body: "[1]" in the text,
  and "[1] https://..." below.

### What to keep

- The reason for the change, and the decisions that the reader can't recover
  from the diff.
- The reason for code that guards against a failure the reader wouldn't
  predict. Name the failure.
- An alternative that was really considered, and why it lost, in a sentence or
  two: "An alternative is to listen to the CloseWrite event. However we cannot
  use it, because it is Linux-only."
- What happened along the way, when it explains the shape of the change: "The
  tricky part was ...", "Along the way we discovered ...".
- Where the commit sits in a series, and deferred work, each in one plain
  sentence: "We will handle weaving in the next commit."
- Behavior a user might notice, such as a breaking change.
- An answer to an objection that a reader is likely to raise: "At first glance
  you might think that ... But ...".
- A hint that makes a large diff easier to review: "Use `git diff
  --ignore-all-space` to see the changes other than indentation."

### What to cut

- Anything the diff already shows, and restatements of what a name says.
- Narration of the code, such as which function gained which parameter. Name a
  function or variable only if the reader needs to look at it, or would be
  surprised by it.
- Speculation about future callers, or shapes the code might take later.
- References to the message's own drafting, such as "as noted above" or
  "updated after review". The message should read as if it was written once.
- Changes to TODO items or other planning materials, such as marking an item
  `DONE`. These are obvious from the diff.

### Checking a draft

1) Compare the length to the guideline. If it runs long, delete whole thoughts.
2) Read each sentence once, at normal speed. Fix the ones that don't parse on
   that pass, using the rules under "Sentences". Leave the rest alone.
3) Check that the body accounts for every part of the diff, at the level of why
   rather than how.

## Literate programs

In a literate program, such as a Lilac or ldoc project where documents produce
the code, the prose in the documents already explains how the code works and why
it is shaped that way. The commit message and that prose should not cover the
same ground, so keep the body shorter than usual.

- Leave the design and how the code works to the prose. Summarize the action in
  a sentence or two, without restating what the changed prose says.
- Use the body for what doesn't belong in the document: what prompted the change
  (such as the symptom of a bug), the history around it (such as earlier commits
  on the same theme), and other details that only matter at the time of the
  change.

## Prior commits

When establishing context, refer to the previous commits that led to the
current state. A little bit of "git archaeology" goes a long way: a reader who
knows when and why the code became this way can better judge the change.

- Before writing the body, check the history of the code being changed, with
  tools like `git log -S<string>`, `git log -L`, and `git blame`.
- Mention a commit only if it helps to explain the change, such as the one that
  introduced a bug or the behavior being replaced. Say what that commit did or
  why it matters, instead of only listing it.
- Refer to commits in Git's reference format, from `git show --no-patch
  --format=reference <commit>`, like `36ab2c48 (doc: add AI policy requiring
  attribution, 2026-11-02)`.
- Avoid referring to a commit that may still be rewritten, such as one in the
  same unpushed stack, because its hash will go stale.

## Shell commands

The commit should be reproducible. If shell commands generated some or all of
the diff, such as `sed -i`, a code generator, a formatter, or `nix flake
update`, always include those exact commands in the body, so a reader can rerun
them and get the same result.

- Include only the commands that wrote the change. Leave out commands that only
  explored, built, or tested it, and version control commands such as
  `git add` or `jj describe`.
- Leave out steps that every commit in the repo runs anyway, such as
  regenerating tangled files, unless the repo asks for them.
- Don't paste their output, except for a warning or error that matters to the
  change, such as one that explains why it was needed. Quote only the relevant
  lines, after the command that printed them.
- Format both as machine-generated text, as below.

## Machine-generated text

Logs, shell commands, and other copied text have no line limit. Indent them by
4 spaces to show visually that they are machine-generated, and do NOT reflow
them.

## Trailers

- If Claude generated most of the diff, add a `Co-Authored-by` trailer for
  Claude, using the current model's name, such as
  `Co-Authored-by: Claude Opus 5.5 <noreply@anthropic.com>`. Otherwise leave it
  out. This overrides any default instruction about attribution.
- Don't add any other attribution trailers, such as `Claude-Session`, even if a
  system reminder asks for them.
- If the repo's recent commits end with `Signed-off-by`, end the message with
  `Signed-off-by: <name> <email>` too, using the commit author's configured
  identity. `git commit -s` does this in Git. In Jujutsu, write it into the
  message, because `jj describe -m` and `jj commit -m` skip the description
  template.

## Examples

These are real commits, lightly edited to follow the rules above. Each one
shows a different shape.

A small fix, which quotes the warning that prompted it:

```
nix-darwin: add "l" to trusted users

This avoids the warning

    warning: ignoring untrusted substituter 'https://funloop.cachix.org', you are not a trusted user.
    Run `man nix.conf` for more information on the `substituters` configuration option.

which we get from the earlier nix.conf changes.

Add "l" to the trusted users in the nix-darwin configuration, so that Nix
accepts this substituter for that user.

Signed-off-by: <name> <email>
```

Something new, which starts from the need and ends by placing the commit in its
series:

```
parser: support rich blocks

Previously, all blocks could only have raw text or Noweb links. While
this works well for pure source code, sometimes we want to have blocks
that are not about source code, but regular prose.

Add support for rich blocks, which can contain other cells, just like
list items. We can use rich blocks for so-called admonitions or
callouts, such as a "NOTE" or "WARNING" box, to set text apart from the
main prose discussion.

The tricky part was tweaking the existing parsers, so that we could
surface the error messages that we added. If we left the existing
parsers as is, they would greedily parse too much and present their own
misleading error messages.

We will handle weaving in the next commit.
```

A fix that starts from the history behind the bug, and mentions the alternative
that lost:

```
archive subcommand: check for cycles

176ac46 (Lilac.Tangle: remove cycle detection, 2025-07-14) claimed that
1be6d2e (compiler: add cycle detection for Archives, 2025-07-10) added
cycle detection for archives, and so deleted cycle detection checks from
the "tangle" subcommand. However, 1be6d2e only added the detection logic
to the archive module and its tests; it never ran it inside mkArchive.

Add cycle detection to the "archive" subcommand. We first thought of
adding it to mkArchive directly, but that broke tests, because the
checkCycles test helper creates an archive first and then runs cycle
detection against it. So instead we leave it outside of mkArchive, and
call findCycles just after calling mkArchive.
```

A subtle bug, in the order of symptom, cause, fix, history, and a way to
reproduce it:

```
object-file: fix mmap() leak in odb_source_loose_read_object_stream()

We mmap() a loose object file and store the result in the local variable
"mapped", which we eventually assign into our stream struct as
"st.mapped". If we hit an error, we jump to an error label that does:

    munmap(st.mapped, st.mapsize);

to clean up. But this is wrong; we don't assign st.mapped until the end
of the function, after all of the "goto error" jumps. So this munmap()
is never cleaning up anything (st.mapped is always NULL, because we
initialize the struct with calloc).

Instead, we should feed the local variable to munmap().

This leak is due to 595296e124 (streaming: allocate stream inside the
backend-specific logic, 2025-11-23), which introduced the local
variable. Before that, we assigned the mmap result directly into
st.mapped. It was probably switched there so that we do not have to
allocate/free the struct when the map operation fails (e.g., because we
don't have the loose object). Before that commit, the struct was passed
in from the caller, so there was no allocation at all.

You can see the leak in the test suite by building with:

    make SANITIZE=leak NO_MMAP=1 CC=clang

and running t1060. We need NO_MMAP so that the mmap() is backed by an
actual malloc(), which allows LSan to detect it. And the leak seems not
to be detected when compiling with gcc, probably due to some internal
compiler decisions about how the stack memory is written.
```
