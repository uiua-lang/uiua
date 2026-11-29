# Uiua Todo

# 0.20 - 202?-??-??

- Forbid certain values from being comptime outputs
- Sided `reshape`
- `reshape` with multiple `infinity`s
- Maps rework
  - Array key metadata only
  - Make existing map functions work on box pairs
- `under` `on` dyadic constant
- Docs
  - `anti` inverse list
  - "More Inverses" Tutorial
- Maybe:
  - Special glyph for labels
  - Syntax-aware strings/format strings
  - `uiua shell`
  - Useful behavior for noadic functions in `rows`, `inventory`, `table`, and `stencil`
  - `fold` subscripts
    - Controls number of auto-accumulators

# 1.0 - 202?-??-??

- Proofread and update all docs and tutorial
- Self-host the Uiua site
- Stabilize `&ffi`

## Planned Features

Features that are planned to be implemented in the future.

- Stackless execution trees?
- Step debugging
- Better compiler IR system
  - Make the stack only exist at compile time?
- Dead code elimination
  - Eliminate unused anonymous functions
- Dynamic modules
  - A system by which the public interface of a module can be specified
  - Instances of a dynamic module can be loaded at runtime
  - Enables things from simple config files to game mods
- System APIs
  - File metadata
    - `&fmeta` to get metadata about a file
    - Should somehow provide:
      - size
      - kind (file, directory, symlink)
      - create/modify/access times
      - permissions
    - It's possible this should be multiple functions
      - `&fsize`
      - `&fkind`
      - `&ftime`
      - `&fperm`

## Potential Features

Features that could be implemented, but are not currently planned.

- Channels
- Multimedia
  - Sound input
    - Something akin to `&ast` but for input
    - `&arec` to record audio for some duration
      - Maybe it should be a modifier that records until its function returns false?

## Open to Implementation

These features are not strictly on the roadmap, but PRs that implement them will likely be accepted.

Feel free to make PRs to the list itself as well.

- Better complex `⌈`/`⌊`/`⁅`/`◿`, `<`/`>`/`≤`/`≥`, `↥`/`↧`
- Pad link from Gist
- Additional optimizations
  - `/F⇌`
  - `⍜⇌/F`
