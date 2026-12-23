# One Claude session per repo

Each repo has at most one Claude Code session that owns it. Other sessions send
the owner their change requests instead of editing the repo themselves.

## Session names

`ListAgents` shows session names but not working directories, so names are how
sessions find the owner of a repo.

- The session that owns a repo is named `<dir>-<suffix>`, where `<dir>` is the
  basename of the repo's directory and `<suffix>` is short and has no hyphens.
  For example, the owner of `~/syscfg` is named like `syscfg-d1`.
- To find a repo's owner, compare everything before the last hyphen of each
  session's name against the repo's directory name. `lilac-legacy-a2` owns
  `lilac-legacy`, not `lilac`.
- Claude Code names a new session this way by default (after its working
  directory, plus a short suffix). Keep that name. Don't rename the session
  after its task.
- If your session's name doesn't follow the convention, ask the user to rename
  it with `/rename <dir>-<suffix>` (alias `/name`). A new session can be started
  with a chosen name using `claude -n <name>`.

## Changing files in another repo

Before changing files in a repo other than your own working directory, run
`ListAgents`. If a session owns that repo, send it the request with
`SendMessage` and don't edit the files yourself. If no session owns it, ask the
user.

## Requests from other sessions

When you own a repo and get a request from another session, handle it under
this repo's own rules (CLAUDE.md, tests, and so on). Check with the user before
anything hard to undo, such as commits, pushes, deletions, or history rewrites.

# Jujutsu repos

If a repo has a `.jj` directory, use `jj`, not `git`, for anything that writes
to the repo: committing (`jj commit`, `jj describe`, `jj squash`), rebasing,
moving bookmarks, and pushing (`jj git push`). Running `git commit` or another
writing Git command in a colocated jj repo leaves a duplicate commit behind in
`jj log`. Read-only Git commands such as `git status`, `git log`, and
`git diff` are fine. A detached `HEAD` (Git reports the current branch as
`HEAD`) is a sign that the repo is a jj repo.

# Shell aliases

The shell that the Bash tool runs has interactive aliases for `cp`, `mv`, and
`rm` (`cp -ivr`, `mv -iv`, `rm -Iv`). They ask for confirmation before
overwriting or deleting, and the prompt hangs the command until it times out.
Write `\cp`, `\mv`, and `\rm` instead, to skip the aliases. Add `-r` where you
need it, because plain `\cp` doesn't copy directories recursively.

# Small commits

Commit each step of a change as soon as it's done, without asking first. This
covers the work the user asks for in this session. For a request from another
session, still check with the user before committing. Never push without
asking.

- Plan the work as a series of small steps before starting, so that it comes
  out in that order, instead of splitting a finished change afterwards.
- Keep each step to one thing: a refactor apart from the change in behavior it
  prepares for, and each independent fix or feature apart from the others. Keep
  a change together with its own tests and documentation.
- Every commit must pass the repo's checks (build, lint, tests) on its own. Run
  them before each commit. If a step can't pass alone, combine it with the
  next one.
- Follow the `commit-messages` skill for each commit.

# Living docs

Some repos keep living docs, such as an overview, an architecture, and a list
of invariants, each starting with a `Freshness: <SHA>` line. In such a repo:

- Read the overview and the architecture before a change that spans several
  parts of the code, and the conventions before writing new code.
- A doc describes the code at its `Freshness` commit, not as it is now.
  Before relying on a claim, check whether the code it links to changed since
  then, and if it did, read the code instead. This lists those changes:

      ~/.claude/skills/fresh-living-docs/check-docs.bb --target HEAD --touched <doc>

- Leave the living docs alone as part of other work, apart from a minimal
  edit that the change can't do without (see "Rules for both" in the
  `fresh-living-docs` skill). If your change makes a claim in them wrong,
  list it in the series' cover letter instead (see the `ddx-series` skill).
- Read the invariants before you plan any change to how the code behaves.
  Compare the plan with each promise, not only with those that link to the
  code you'll change, because new code can break a promise too.
- If the best change that you can find goes against an invariant, stop and
  ask the user before writing it. Name the invariant, say how the change
  goes against it, and give both ways out: a change that keeps the
  invariant, and what the invariant would have to say instead. Recommend
  one. Never weaken an invariant, or work around it, on your own. If the
  user agrees to change it, follow "Rules for both" in the
  `fresh-living-docs` skill.
- Before each commit, check again that every invariant the change comes near
  still holds, and run its tests if it has any. Say so in the series' cover
  letter (see the `ddx-series` skill).
- When reviewing someone else's change, compare it with the invariants in
  the same way, and report any that it breaks.

# Release notes

Some repos keep release notes, such as `release-notes.org`, `CHANGELOG.md`,
`NEWS`, or a `relnotes/` directory. Never change them as part of a series,
even if a repo's own instructions or skills say to add an entry for each
change. Write them only when the user asks you to prepare a release, from the
commits since the last release. If your change is something users would
notice, say so in the commit message, so that whoever drafts the notes can
find it there.
