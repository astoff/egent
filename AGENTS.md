- Do not commit to main branch or stage things in the main branch
- If told "review in stash", look at the latest git stash. It will contain comments and code changes for you to consider (but not directly copy to the codebase).
- Private symbols start with `-`.  In egent.el, this is expanded via the shorthand mechanism to the usual `egent--` prefix.  In an extension library egent-ext.el, the `-` prefix is expanded to `egent-ext--` and symbols from egent.el are referred to in full.
- Public symbols are always written in full and have the `egent-` prefix.
- Files are split into sections (lines starting with ;;;), make a reasonable choice of section for new additions.
- Use the term "filename", not "path".

## Coding style
- Instead of `(zerop (length s))`, use `string-empty-p` or `(length= s 0)` if s may be string or nil.
- Prefer `pcase` over `cl-case`; prefer `dolist` and variations over simple `cl-loop`.
- Call `sort` with :key instead of the old `(sort seq lessp)` calling convention.
- Don't use map.el,
- Make sure to byte-compile code being benchmarked.
- Work on buffer text, not on strings that are later inserted.  Functions that produce buffer content should insert it at point, piece by piece (`-insert-block`, `-insert-label`, ...), rather than build and return a string with `concat`/`propertize`.  Change existing text in place (`put-text-property`, `add-face-text-property`, `move-to-column`, ...)  rather than re-rendering it.  Keep separate concerns separate: inserting a block must not know about later display states such as collapsing, which operates only on the text already in the buffer (`-collapse-block`).

## Target Emacs 31
Several operations from `cl-lib` now have a plain, non-`cl-` core equivalent.  Prefer the right-hand side below:
- `cl-some` / `cl-every` → `any` / `all`
- `cl-incf` / `cl-decf` → `incf` / `decf`
- `cl-oddp` / `cl-evenp` / `cl-plusp` / `cl-minusp` → `oddp` / `evenp` / `plusp` / `minusp`
- `seq-take` / `seq-drop` → `take` / `drop`
- `(not (eq (gethash k table 'missing) 'missing))`-style sentinel checks → `hash-table-contains-p`, when only presence matters, not the value
- `cl-member-if` → `member-if`
- A `while` loop whose condition is "keep going while this binding is non-nil" → `while-let`
- Stripping a fixed leading/trailing run of a predicate from a list → `take-while` / `drop-while`
