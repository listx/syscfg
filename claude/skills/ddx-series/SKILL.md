---
name: ddx-series
description: >-
  Publish a ddx series that explains a task's commits step by step. Use this at
  the end of every task in which you made commits, after the last commit, and
  again whenever you rewrite those commits (amend, rebase, squash, or add more),
  to publish the next version of the same series. Also use it when the user
  mentions ddx, a series, a layout, a cover letter, or review comments.
---

# Explaining commits with ddx

ddx reviews Git patch series. Each commit in a series has a *layout*: its hunks
in the order a reader should see them, with *hunk messages* between them. Like
a commit message, a hunk message is written by the author, for the reviewer. At
the end of every task in which you made commits, publish those commits as a ddx
series whose layouts explain them, hunk by hunk.

If `ddx` isn't on `PATH`, use `~/prog/ddx/target/release/ddx`.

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
already says everything a letter would.

The cover letter is the message for the version as a whole, and reviewers give
it a verdict like any commit message. A reviewer reads it first, to learn why
the series exists, how its commits fit together, and where to look hardest.
Write it in the style that the `commit-messages` skill gives for a message body:
its voice, sentence rules, and what to keep and cut. But don't repeat the
commits' own messages.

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

In a long series, group the commits by their role and give each group a
sentence, instead of giving each commit one. Such a note can also go in the
commit list, indented under the group it describes.

Two or three commits need only a few sentences. A larger series can need 100 to
300 words. As with a commit message, the length follows how much the reader
can't get from the commits themselves.

### Later versions

Start with what changed since the previous version, then keep the rest of the
letter, updated, so that it still stands on its own.

- Introduce the changes with a sentence that says what they answer ("This
  version answers the review of v1, with small changes:"), then list them, one
  per item. Say which commit each change is in.
- Say when a commit was added, dropped, or moved, and why. A dropped commit
  that might return as its own series says so.
- If the end result is the same and only the steps changed, say so.
- If the version is rebased onto a newer `main`, say so.

### Example

Adapted from a cover letter by Jeff King in Git:

```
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

## Explain every hunk

The emphasis is on thorough explanation. A reader should understand each commit
from its message and layout together, without reaching for anything else.

- Group the hunks that belong together, and order the groups to match the order
  of the steps that the commit message gives in the imperative mood.
- Put a hunk message before each group, saying what the group does and why.
- Don't repeat what the reader already has. The commit message is shown with
  the layout, and in a literate program the Org prose inside the hunks already
  explains the code beside it. A hunk message adds only what those leave out.
- Use hunk messages to point out what the reader can't see in the diff in front
  of them: code outside the hunks that the change relies on or affects, a
  caller or test that keeps working because of it, a subtle line whose effect
  is easy to miss, how hunks in different files connect, or what produced a
  hunk. When the commit message or the hunk's own Org prose already explains a
  group and nothing else is worth pointing out, keep its hunk message to a line
  that names the step, and link to the explanation instead of restating it.
- Don't leave any hunk unexplained, including small ones such as regenerated
  output or a renamed reference; say what produced them.
- Write the explanation as hunk messages, not as `ddx comment` threads. Threads
  are for reviewers.
- Write hunk messages precise enough to be questioned line by line. Reviewers
  can comment on a single line of a hunk message, so make each claim specific
  and checkable rather than general.
- Wrap each hunk message's text at 72 columns, with newlines in the `"text"`
  string, and wrap the cover letter the same way. The TUI doesn't wrap long
  lines: it cuts them off at the pane's edge with `›`. Short lines also give
  reviewers precise lines to comment on.
- When two parts of one hunk belong to different steps, split the hunk: copy
  its piece once per part, and set `old_lines` and `new_lines` on each copy so
  that together they cover every changed line of the hunk exactly once. Each
  piece then shows only its own lines. Keep a hunk whole when all of it belongs
  to one step.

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

1. Find the base (normally `main`'s commit; see "Base each series on `main`")
   and the tip as Git commit IDs. In a jj repo, use
   `jj log --no-graph -r <rev> -T commit_id`, because ddx can't parse jj change
   IDs. In a colocated repo, `HEAD~` and `HEAD` also work.

2. Print the default layouts:

       ddx layout <base> <tip> > layout.json

   This prints `[{"commit": <id>, "layout": [<entry>...]}]`, with one entry per
   hunk:

       {"kind": "piece",
        "old": {"path": ..., "blob": ...}, "new": {"path": ..., "blob": ...},
        "old_lines": {"start": ..., "count": ...},
        "new_lines": {"start": ..., "count": ...}}

   A side with no lines, such as `old_lines` for a pure addition, is left out.

3. Reorder the pieces and insert hunk messages, as
   `{"kind": "prose", "text": "..."}` entries, before each group. Split pieces
   here too, where a hunk spans two steps. `jq` works well for this. Write the
   files in your scratchpad directory, not in the repo.

4. Publish as Claude (see "Publish as Claude" above), and fix any link
   warnings it prints:

       ddx publish <base> <tip> --layout layout.json [--cover-letter cover.txt] [--series <id>]

   It prints `<series-id> v<N>`. Keep the ID for later versions.

5. Check the result with `ddx read <series-id>`, and fix any hunk message that
   no longer matches its hunks.

`publish` refuses a layout that leaves out a hunk or overlaps one ("has N
unplaced changes..."), so a layout can't drop changes silently. Fix the layout
instead of working around the error.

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
  the user has resolved every thread, or tells you to go ahead. Then make all
  the agreed changes, and publish them together as one new version with
  `--series <id>`.

## Asking for review

When you publish a series or a new version of one, end your reply to the user
with a call to action to review it. Give the series ID and version, say how many
commits it covers, and tell them how to open it, for example:

    Please review series <series-id> v<N> (3 commits): run `ddx` in <repo> to
    open it in the TUI, or `ddx read <series-id>` to read it in the terminal.

Put this at the end of the reply, on its own, so that it isn't lost among the
other details of the task. After answering threads, end the reply the same
way, asking the user to read your replies and saying how many threads you
answered.

## Sharing

Publishing is local and needs no `ddx init`. Never run `ddx push` without
asking the user.
