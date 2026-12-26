---
name: ddx-series
description: >-
  Publish a task's commits as a ddx series for review. Use this at the end of
  every task in which you made commits, after the last commit, and again
  whenever you rewrite those commits (amend, rebase, squash, or add more), to
  publish the next version of the same series. If the repo has a plan
  (plan.org, plan.ldoc, or todo.ldoc), its update is part of the series, as
  the last commit. Also use it when the user mentions ddx, a series, a layout,
  a hunk message, a cover letter, or review comments.
---

# Explaining commits with ddx

ddx reviews Git patch series. Each commit in a series has a *layout*: its hunks
in the order a reader should see them, with *hunk messages* between them. Like
a commit message, a hunk message is written by the author, for the reviewer. At
the end of every task in which you made commits, publish those commits as a ddx
series, with each commit's hunks in reading order and hunk messages only where
the reviewer needs one.

Run the `ddx` on `PATH`. Don't run a build in `~/prog/ddx`: it can be ahead
of the installed ddx and write data that the installed one can't read.

## One series per task

- Publish one series per task, not one per commit. The task's commits are one
  version of the series.
- When you rewrite the commits later (amend, rebase, squash, or add more),
  publish the next version of the same series with `--series <id>`. Don't start
  a new series. For changes that reviewers asked for in threads, wait until
  their discussion ends (see "Answering review comments").
- Write a cover letter when the version has more than one commit (see "Cover
  letter").

## Cover letter

Pass a cover letter with `--cover-letter <file>` when the version has more than
one commit. For a single commit, leave it out, because the commit message
already says everything a letter would, unless the commit affects living docs
or comes near an invariant (see item 5 under "The first version").

The cover letter is the message for the version as a whole, and reviewers give
it a verdict like any commit message. A reviewer reads it first, to learn why
the series exists, how its commits fit together, and where to look hardest.
Write it in the style that the `commit-messages` skill gives for a message body:
its voice, sentence rules, and what to keep and cut. But don't repeat the
commits' own messages.

Start every cover letter, in every version, with a subject: a one-line summary
of the whole series, under about 72 characters, in the `<area>: <action>` form
of a commit title, followed by a blank line. ddx uses that line as the series'
subject in `ddx bases`, and `ddx merge` uses it to title the merge commit, as
`git format-patch` does. Keep the same subject across versions unless the
series' scope changes. Never put "what changed since vN" on the first line.

End the letter with a list of the version's commits, one per line, each as a
`[patch K]` link followed by the commit's title, indented by 2 spaces. ddx shows
the commits anyway, but the list lets a reviewer quote a range of lines in a
comment on the letter and talk about those commits together.

### The first version

Cover these in order, skipping any that don't apply:

1) What prompted the series, such as a bug, a request, or an earlier series.
   Give the problem at the level of the whole series, and leave the details
   to the commits.
2) The goal, and how the commits get there. Name the commit that does the main
   work, and say what the others are for: "[patch 4] is what this series is
   for. [patch 3] is the setup that it needs, and [patch 1] and [patch 2] fix
   bugs that we found along the way."
3) Where to look hardest: the commit that is risky, a judgment call, or
   optional. "[patch 2] is the interesting one; [patch 1] is a cleanup that it
   needs."
4) What the series leaves out on purpose, and the follow-ups it suggests, one
   plain sentence each.
5) In a repo with living docs (see the `fresh-living-docs` skill), the docs
   that the series makes wrong or incomplete, near the end, before the
   commit list.
   Give one line per claim, naming the doc:

       Living docs:
         architecture: sync now depends on cache ([patch 3])
         glossary: new term "fetch window" ([patch 2])
         invariants: "Never lose review data" still holds, because the new
           push also retries when the remote moved ([patch 3])

   The `invariants` lines differ from the rest, because they also cover
   promises that the series keeps. Give one to each invariant that the
   series comes near, meaning that a mistake in the series could break it,
   even in code that the invariant doesn't link to. Say why it still holds,
   in terms that a reviewer can check, or name the commit that changes it
   with the user's agreement.

   Write `Living docs: none affected` when no claim is affected and the
   series comes near no invariant, so that a refresh and a reviewer can tell
   that you checked. Leave the docs to the next refresh, which
   starts from this list after the merge, except for a minimal edit that
   the series can't do without (see "Rules for both" in the
   `fresh-living-docs` skill). List such an edit here too. Keep the list
   current in later versions. A series of one commit that affects a living
   doc, or comes near an invariant, still needs a cover letter, for this
   list.
6) In a repo with release notes, if the series changes something users
   would notice, a draft of its entry, just before the commit list:

       Release notes:
         Add a --dry-run option to sync ([patch 2])

   Leave this out when users would notice nothing. Don't edit the release
   notes themselves; they're written when preparing a release, from these
   drafts and the commit messages.

In a long series, group the commits by their role and give each group a
sentence, instead of giving each commit one. Such a note can also go in the
commit list, indented under the group it describes.

Two or three commits need only a few sentences. A larger series can need 100 to
300 words. As with a commit message, the length follows how much the reader
can't get from the commits themselves.

### Later versions

After the subject, start with what changed since the previous version, then
keep the rest of the letter, updated, so that it still stands on its own.

- Introduce the changes with a sentence that says what they answer ("This
  version answers the review of v1, with small changes:"), then list them, one
  per item. Say which commit each change is in. Keep each item to a line, and
  give the details in a hunk message where the change is (see "Hunk
  messages").
- Say when a commit was added, dropped, or moved, and why. A dropped commit
  that might return as its own series says so.
- If the end result is the same and only the steps changed, say so.
- If the version is rebased onto a newer `main`, say so.

### Example

Adapted from a cover letter by Jeff King in Git:

```
t: run unit tests through test-lib.sh

CI showed us a failing unit test, but none of its output, because the
unit-test binary runs under prove, which swallows its TAP output. That
is a symptom of a bigger problem: unit tests skip the setup that
test-lib.sh does for every other test.

[patch 5] is what this series is for. It runs the unit-test binary from
an ordinary test script, and [patch 4] teaches test-lib.sh what that
needs. Writing them turned up three bugs, which [patch 1] to [patch 3]
fix.

[patch 6] to [patch 8] are cleanups that the new script makes possible.
Look hardest at the last two, which drop code that someone might still
use.

The series leaves alone the test-lib options that unit tests currently
ignore. Those could go in a follow-up.

  [patch 1] unit-tests: report the correct unexpected argument
  [patch 2] test-lib: drop unused test_external_has_tap variable
  [patch 3] test-lib: stop inventing a JUnit testcase for empty suites
  [patch 4] test-lib: allow an external program to supply TAP output
  [patch 5] t: run clar unit tests through test-lib.sh
  [patch 6] t: drop redundant unit-test invocations
  [patch 7] test-tool: drop the run-command testsuite mode
  [patch 8] test-lib: drop the shell JUnit XML reporting code
```

## Base each series on `main`

- Start each new task's commits from `main` (in jj, `jj new main`), and publish
  the series with `main`'s commit as its base. Don't build on another unmerged
  series, or on whatever the working copy happens to be on.
- Stack a series on another unmerged one only when the new work truly can't be
  written without it. Then say so in the cover letter: name the series it
  depends on, and say that it can't be merged before that one.
- Later versions of a series keep their own base, unless the user asks for a
  rebase onto a newer `main`.

The user merges series into `next` one at a time, so series based on `main` can
be reviewed and merged in any order.

## Merge a series; don't rebase it

When asked to merge a series, or to merge the series the user approved, merge
it into `next` unless the user names another branch. A series is approved when
the user has given a good verdict on its message and on every piece.

- Make a merge commit of the series' tip as reviewed. In jj, run
  `jj new <target> <series-tip>`, describe it, and move the target's bookmark
  to it. Don't rebase the series onto the target to keep history linear.
- Resolve any conflicts in the merge commit, not by rewriting the series'
  commits, so that the commits merged are the ones reviewed.
- Rebase only when a series is far behind its target, for example when its base
  is very old or the merge would be large. Then say so in the cover letter of
  the new version.

## Publish as Claude

Run every ddx command that writes (`publish`, `comment`, `reply`, `resolve`,
`answered`) as Claude, not as the user, by overriding Git's identity in the
environment:

    GIT_CONFIG_COUNT=2 \
    GIT_CONFIG_KEY_0=user.email GIT_CONFIG_VALUE_0=noreply@anthropic.com \
    GIT_CONFIG_KEY_1=user.name GIT_CONFIG_VALUE_1=Claude \
    ddx publish <base> <tip> ...

ddx takes its actor from `user.email` and `user.name`. The user reviews your
series as its maintainer, and ddx ignores a series author's verdicts on their
own series, so the author must be Claude. Use the same identity for every later
version (`--series <id>`), because ddx lets only the series author publish
them. Don't change the user's Git config to do this.

## Order the commits

Order the commits so that the series reads as if it was planned that way:
each commit builds on the ones before it, and none takes back what an
earlier one added.

- Put a refactor before the change in behavior that it prepares for, and
  groundwork before the commits that use it.
- If you find a refactor only after the commits that need it, such as code
  that you've now copied into a second place, don't add it at the end as a
  cleanup. Make it the first commit, and rebase the others onto it. In jj,
  `jj new --insert-before <first commit> -m <message>` makes a new change
  before them, and jj rebases them onto it as you work. Resolve any
  conflicts in the commits that follow.
- This holds for a later version too, even if the commits after it were
  already reviewed. In the cover letter, say that the commits were
  reordered, and whether the end result is the same.
- A fix to a commit in the same series goes into that commit, not into a
  commit of its own.
- If the repo has a plan, its update comes last (see "End with the plan").

## End with the plan

Some repos keep a `plan.org`, at the root or in a directory such as `doc/`,
with `TODO` items for planned work. In such a repo, end every series with one
commit that brings the plan up to date with what the series did. Find it with
`git ls-files 'plan.org' '*/plan.org'`. The plan isn't a living doc, so don't
leave it to a refresh.

In an ldoc repo, look for `plan.ldoc` or `todo.ldoc` instead. Every item there
is a section of its own, and a finished item is deleted, not marked `DONE`.

Read the whole plan, not only the item you worked on, because a series can
also settle or change an item that nobody mentioned. Then:

- In a `plan.org`, change `TODO` to `DONE` on each item that the series
  completes. Keep the item and its text. Clearing out `DONE` items is a
  separate job, which some repos do when they prepare a release.
- In an ldoc plan, delete the whole section of each item that the series
  completes, even if the headings there say `TODO` or `DONE`. Git keeps its
  history. Leave alone any `DONE` sections that were there before the series.
  If other text links to the deleted section's ID, `ldoc check` reports those
  links. In the same commit, point each one at the document or section that
  covers the topic now.
- If the series completes only part of an item, leave it open, and edit its
  text to say what is done and what is left.
- Correct any open item that the series makes wrong, such as one that names
  code that the series renamed, or that waited for something it added.
- Add an item for each follow-up that the series leaves behind and that is
  worth doing, such as those that the cover letter suggests. Put it where the
  plan says new items go (usually the backlog), and check first that the plan
  doesn't have it already. Don't add ideas that nobody would miss.
- Leave the rest alone. Don't reprioritize or reword items that the series
  doesn't affect.

If the series changes nothing in the plan, don't make a commit for it. Say in
your reply to the user that you checked the plan and that nothing in it
changed.

Keep this commit last in every version. When a later version changes what the
series completes or leaves open, fold the correction into this commit instead
of adding a second one, and move it back to the end if you added commits after
it.

## Order the hunks

- Group the hunks that belong together, and order the groups to match the order
  of the steps that the commit message gives in the imperative mood.
- In a literate repo, put all tangled output at the bottom of each commit's
  layout, collapsed (see "Collapse tangled output").
- Put any other generated hunks, such as a lock file, right after the hunk that
  produced them.
- When two parts of one hunk belong to different steps, split the hunk: copy
  its piece once per part, and set `old_lines` and `new_lines` on each copy so
  that together they cover every changed line of the hunk exactly once. Each
  piece then shows only its own lines. Keep a hunk whole when all of it belongs
  to one step.

### Collapse tangled output

In a literate repo, the tangled files repeat what the hunks of the documents
(`.org` or `.ldoc`) already show.
In every commit, move all pieces of tangled files to the end of the layout,
after every other piece and hunk message, and set `"collapsed": true` on each.
ddx then shows only their headings until the reader unfolds them. Don't leave
them out, because `publish` needs every hunk placed.

In a Lilac repo, a file is tangled unless `nonTangledPathspecs` in `Lilac.toml`
excludes it. Those entries are Git pathspecs, so list the tangled files that the
series touches by passing every entry to `git log`, each in single quotes:

    git log --format= --name-only --no-renames <base>..<tip> -- \
        '<pathspec>'... | sort -u > tangled.txt

In an ldoc repo (one with an `ldoc.toml`), ldoc itself knows which files are
handwritten. Run this from the project's root, with the series' tip checked out:

    git log --format= --name-only --no-renames <base>..<tip> -- ':!*.ldoc' \
        | sort -u > files.txt
    ldoc lint < files.txt | sort > handwritten.txt
    comm -23 files.txt handwritten.txt > tangled.txt

Lint exits with 1 if there are handwritten files, which is fine here. It reads the
documents as they are now, so a tangled file that the series deletes counts as
handwritten. Add such a file to `tangled.txt` by hand.

In both cases, check that the list has no documents or other handwritten files.
Then move and collapse their pieces, which keeps the order of everything else:

    jq --rawfile t tangled.txt '
      ($t | split("\n")) as $t
      | def tangled: (.new // .old).path | IN($t[]);
        map(.layout |= map(select(tangled | not))
                       + map(select(tangled) | .collapsed = true))
    ' layout.json > collapsed.json

## Hunk messages

Most hunks need no message. The commit message says what the commit does and
why, the diff shows how, and in a literate program the prose inside the
hunks explains the code beside it. A hunk message that repeats any of these, or
only names the step that follows, makes the reviewer read the same thing twice.

Think of a hunk message as the notes that Git contributors write below the
`---` line of a mailed patch. Those notes take part in the review but stay out
of the commit message, because they matter only while the change is reviewed.
For each thing you want to tell the reviewer, ask:

- Would someone reading the history in two years want it? Put it in the commit
  message.
- Does it matter only to the reviewer, now? It can be a hunk message.
- Is it about the series as a whole? Put it in the cover letter.

Write a hunk message only when it says one of these:

1) The diff misleads. Say how to read it: a hunk that seems to drop one branch
   of a conditional but drops the other, code that moved but shows as removed
   and added, or a hunk that is mostly whitespace.
2) The hunk relies on something the diff doesn't show. Point out a context line
   whose meaning isn't obvious, a line that looks wrong but is safe, or code
   outside the hunks that keeps working because of the change.
3) You considered another way to write this spot and rejected it, and a
   reviewer is likely to suggest it. Say why you didn't take it.
4) You aren't sure the hunk is right. Say what you checked and what a reviewer
   should check. Don't invent doubt that you don't have.
5) You noticed something nearby, such as a bug or a cleanup, and left it alone
   on purpose. Say whether it's worth a follow-up.
6) You tested the hunk in a way the commit message doesn't mention, or you
   couldn't test it.
7) The hunk changed since the previous version of the commit. Say what changed
   and why, such as the review comment it answers. Say nothing about hunks that
   didn't change.
8) The hunk rewrites prose, and the diff hides what changed in meaning, such
   as a reflowed paragraph, or a claim changed by a few words in a long
   sentence. Say what changed in meaning, and what didn't: "The only change in
   meaning is that sync now depends on the cache. The rest is reflow."

A note about the commit as a whole that doesn't belong in its message, such as
that it's optional, that it could be squashed into the one before, or that it
is new in this version, goes in a hunk message before the first hunk. So does
a change since the previous version that isn't in any one hunk, such as a
reworded commit message.

Make each hunk message one point, in a few sentences. Write it as the author
talking to the reviewer: "I" is fine here, and so is a question. Most commits
need no hunk message at all.

- Write your notes for the reviewer as hunk messages, not as `ddx comment`
  threads. Threads are for reviewers, except for open questions in a document
  (see "Asking open questions").
- Write hunk messages precise enough to be questioned line by line. Reviewers
  can comment on a single line of a hunk message, so make each claim specific
  and checkable rather than general.
- Wrap each hunk message's text at 72 columns, with newlines in the `"text"`
  string, and wrap the cover letter the same way. The TUI doesn't wrap long
  lines: it cuts them off at the pane's edge with `›`. Short lines also give
  reviewers precise lines to comment on.

### Examples

Adapted from notes by Jeff King and René Scharfe in Git. Each sits before the
hunk it's about.

The diff misleads:

```
The diff makes it look as if this drops the first branch of the
if/else. It drops the else branch instead: the loop moved out one
level, to where the else branch was, and the two looked alike.
```

A line in the context that looks wrong:

```
"bad_offset = offset - 1" in the context looks like it could go
negative, but offset has always advanced at least once by this
point.
```

An alternative left out:

```
This could be shorter, without repeating the usage_with_options()
call. I kept the if/else cascade because it shows each case on its
own.
```

A change since the previous version:

```
Changed since v1: the duplicate check now runs only when we show the
usage, as the review of v1 asked, since it costs time on every run.
```

About the commit as a whole, before its first hunk:

```
This commit is optional, which is why it comes last. Nothing else in
the series needs it.
```

## Links

Link hunk messages and cover letters to what they explain, so that a reader can
jump there. In the TUI, links are underlined and Enter follows them.

- `[patch K]`: commit K of the version, counting from 1.
- `[patch K:PATH]`: a file in commit K.
- `[patch K:PATH:A]` or `[patch K:PATH:A-B]`: lines of that file's new side, as
  an editor numbers them.
- `[COMMIT:PATH]` or `[COMMIT:PATH:A-B]`: a file or lines at any commit. COMMIT
  is lowercase hex, at least 7 digits, and the path is required. To point at
  lines that a commit removed, link to them at its parent.

Anything else in brackets, such as `[sic]`, stays plain text. Publishing expands
abbreviated commit IDs to full ones. After the series ID, it prints a
`warning: ...` line for each link to a commit that doesn't exist in the repo, or
that isn't in the version's history (readers may not have it). Fix links that
get the first warning. The second is fine for a deliberate reference to another
branch, but prefer commits in the series' history.

## Workflow

1. If the repo has a plan, check that the last commit brings it up to date
   (see "End with the plan").

2. Find the base (normally `main`'s commit; see "Base each series on `main`")
   and the tip as Git commit IDs. In a jj repo, use
   `jj log --no-graph -r <rev> -T commit_id`, because ddx can't parse jj change
   IDs. In a colocated repo, `HEAD~` and `HEAD` also work.

3. Print the default layouts:

       ddx layout <base> <tip> > layout.json

   This prints `[{"commit": <id>, "layout": [<entry>...]}]`, with one entry per
   hunk:

       {"kind": "piece",
        "old": {"path": ..., "blob": ...}, "new": {"path": ..., "blob": ...},
        "old_lines": {"start": ..., "count": ...},
        "new_lines": {"start": ..., "count": ...}}

   A side with no lines, such as `old_lines` for a pure addition, is left out.

4. Reorder the pieces (see "Order the hunks"), and insert a hunk message, as a
   `{"kind": "hunk-msg", "text": "..."}` entry, only where one is needed (see
   "Hunk messages"). Split pieces here too, where a hunk spans two steps. In a
   literate repo, collapse the tangled output last (see "Collapse tangled
   output"). `jq` works well for this. Write the files in your scratchpad
   directory, not in the repo.

5. Publish as Claude (see "Publish as Claude" above), and fix any link
   warnings it prints:

       ddx publish <base> <tip> --layout layout.json [--cover-letter cover.txt] [--series <id>]

   It prints `<series-id> v<N>`. Keep the ID for later versions.

6. Check the result with `ddx read <series-id>`, and fix any hunk message that
   no longer matches its hunks.

`publish` refuses a layout that leaves out a hunk or overlaps one ("has N
unplaced changes..."), so a layout can't drop changes silently. Fix the layout
instead of working around the error.

## Asking open questions

When a series adds or changes a document that has open questions, such as a
design doc, open one thread per question right after publishing, on the lines of
the question. Do it as Claude (see "Publish as Claude"):

    ddx comment <series-id> --version <N> --commit <K> --file <path> \
        --lines <A-B> -m "Please answer this (Q<n>): ..."

- Start with "Please answer this", so that the thread stands out as a question
  for the user.
- Restate the question briefly and recommend an answer, so that the user can
  answer without opening the document.
- If a later version still has the question, don't open a second thread for it.
- When the user has answered, treat the thread like any other that asks for a
  change (see "Answering review comments"): the change is to fold the answer
  into the document and remove the question.

## Answering review comments

When the user comments on a version and asks you to act on the comments,
answer them in that version's threads. Don't publish a new version or a new
series for them yet.

- Find the open threads with `ddx show <series-id>`, and read them in context
  with `ddx read <series-id> --version <N>`.
- Reply to each thread as Claude, with `ddx reply <series-id> <comment-id>`.
  Answer questions directly. Where a comment asks for a change, say exactly
  how you'll make it, quoting the new code or prose when it's short, so that
  the user can question it in the same thread.
- Once you've replied to a thread, mark it with
  `ddx answered <series-id> <thread-id>`, so that the user can see which
  threads wait on them.
- Don't rewrite the commits while the discussion goes on. The threads discuss
  the commits that the version shows.
- Publish the next version only when the discussion on this one has ended:
  every thread is either resolved or settled on a change that you've agreed
  to make, or the user tells you to go ahead. Then make all the agreed
  changes, and publish them together as one new version with `--series <id>`.
- Leave a thread that agrees on a change open until the change is made. Not
  every thread has to be resolved before the next version.
- After publishing the next version, reply in each of those threads to say
  that the change is done and where it is in the new version, linking to it.
  Don't resolve the thread yourself. The user resolves it once they've
  checked the change.

## Asking for review

When you publish a series or a new version of one, end your reply to the user
with a call to action to review it. Give the series ID and version, say how many
commits it covers, and tell them how to open it, for example:

    Please review series <series-id> v<N> (3 commits): run `ddx` in <repo> to
    open it in the TUI, or `ddx read <series-id>` to read it in the terminal.

Put this at the end of the reply, on its own, so that it isn't lost among the
other details of the task. After answering threads, don't repeat your replies
here: the threads are where the user reads them. End the reply with one line
that says how many threads you answered and how to open the series.

## Sharing

Publishing is local and needs no `ddx init`. Never run `ddx push` without
asking the user.
