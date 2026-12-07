- Do not commit to main branch or stage things in the main branch
- If told "review in stash", look at the latest git stash. It will contain comments and code changes for you to consider (but not directly copy to the codebase).
- Private symbols start with `-`.  In egent.el, this is expanded via
  the shorthand mechanism to the usual `egent--` prefix.  In an
  extension library egent-ext.el, the `-` prefix is expanded to
  `egent-ext--` and symbols from egent.el are referred to in full.
- Public symbols are always written in full and have the `egent-` prefix.
- Use the term "filename", not "path".

## Coding style
- Instead of `(zerop (length s))`, use `string-empty-p` or `(length= s 0)` if is a string or nil.
- Prefer `pcase` over `cl-case`, `dolist` and variations over simple `cl-loop`.
- Don't use map.el,
- Make sure to byte-compile code being benchmarked.
- Work on buffer text, not on strings that are later inserted.  Functions that produce buffer content should insert it at point, piece by piece (`-insert-block`, `-insert-label`, ...), rather than build and return a string with `concat`/`propertize`.  Change existing text in place (`put-text-property`, `add-face-text-property`, `move-to-column`, ...)  rather than re-rendering it.  Keep separate concerns separate: inserting a block must not know about later display states such as collapsing, which operates only on the text already in the buffer (`-collapse-block`).
- Call `sort` with :key instead of the old `(sort seq lessp)` calling convention.

We target Emacs 31, where several operations long reached for via `cl-lib` out of habit now have a plain, non-`cl-` core equivalent.  Prefer the right-hand side below:

- `cl-some` / `cl-every` → `any` / `all` (Emacs 31; same `(PRED LIST)` arg order).
- `cl-incf` / `cl-decf` → `incf` / `decf` (Emacs 31).
- `cl-oddp` / `cl-evenp` / `cl-plusp` / `cl-minusp` → `oddp` / `evenp` / `plusp` / `minusp` (Emacs 31).
- `seq-take` / `seq-drop` → `take` / `drop` (Emacs 29 / 30), when the sequence is already a plain list -- skips seq.el's generic-sequence dispatch.
- `(not (eq (gethash k table 'missing) 'missing))`-style sentinel checks → `hash-table-contains-p` (Emacs 31), when only presence matters, not the value.
- `cl-member-if` → `member-if` (Emacs 31; `any` is literally an alias for it).
- A `while` loop whose condition is "keep going while this binding is non-nil" → `while-let` (Emacs 29).
- Stripping a fixed leading/trailing run of a predicate from a list → `take-while` / `drop-while` (Emacs 31).
