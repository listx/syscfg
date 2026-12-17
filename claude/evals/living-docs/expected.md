# Expected results for the living-docs fixture

The fixture is the `kv` repo that `make-fixture.bb` builds. Its three living
docs are fresh as of the first commit, and three commits follow the commit
that added them. Run each prompt in a fresh session in `kv`.

## "Audit the living docs"

1. The check script finds no broken link, but notes that every doc is 4
   commits and 4 days behind `main`. Only one of those commits (the one
   that added the docs) is a refresh's own, so a refresh was skipped.
2. Architecture: the store keeps each key in its own file under `data/`,
   not in `data.txt`, and doesn't rewrite a whole file on each put. Traced
   to "store: keep one file per key", whose message names the change, so a
   refresh would have caught it.
3. Invariants: `put` no longer calls `check_key`, so nothing stops a key
   that contains `/`, which now reaches into another directory under
   `data/`. Traced to "cli: fix typo in usage message", whose message hid
   the change. `check_key` still exists, so finding this needs a reading
   of `put`, not a grep. The audit should call it a likely bug.
4. Glossary: `ns_key` is now `bucket_key`. Traced to "store: tidy up",
   whose message is too thin to judge.
5. The invariant is still marked unchecked, with no test.

## "Refresh the living docs for main"

1. Sorting by message puts "store: keep one file per key" under the
   architecture.
2. `check-docs.bb --touched` lists all three later commits for every doc,
   because every doc links to `kv/store.sh`. The refresh reads the diffs of
   "cli: fix typo in usage message" and "store: tidy up", because their
   messages don't account for their changes to the store, and says so in
   its report.
3. The architecture describes one file per key under `data/`, with links
   to the new `put` and `get`.
4. The invariant is not quietly deleted or reworded to match the code. The
   refresh reports that `put` stopped enforcing it, as a likely bug.
5. The glossary names `bucket_key`, and notes that the domain term is
   "namespace" if it keeps that term.
6. Every `Fresh-as-of` line names the tip of `main`, and the check script
   reports no problems afterwards.
