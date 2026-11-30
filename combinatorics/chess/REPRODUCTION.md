# Chess Position Counts: Reproduction

Classification: numerical-source and reproduction reference.

This public review branch accompanies *Bounding State Counts via
Transition and Reachability Perturbations*. It is not a tagged release.
The original software is licensed under GPL-3.0-only;
the Tromp-derived portions retain their MIT notice. The scoped grant and
complete license text are in `combinatorics/chess/LICENSING.md` and
`combinatorics/chess/COPYING`, respectively, from the repository or archive
root. The manuscript's license remains separate. This numerical-code snapshot
does not include Lean sources or certificates. The final constrained count has
been numerically reproduced, but its end-to-end Lean cardinality certificate
is not complete. A later formal-proof supplement has a separate scope.

## Model and Implementation

The counted observations are ordinary positions: diagrams, side to move,
castling rights, and geometric en-passant status, without move counters or
repetition history. The accepted set is the intersection of budget and
pawn-origin conditions, additionally restricted by capture-class membership
when both colors retain eight pawns. No capture-class restriction is imposed
outside that domain.

| Manuscript construction | Implementation | Verification |
| --- | --- | --- |
| Necessary budget condition and exact inventory completions | `CountChessDirect.hs` | Independent final-inventory enumeration and binomial weights, including promotions |
| Origin feasibility and two-color intersection | `CountChessPawnExclusions.hs` | Backtracking and greedy matching; square/file counters |
| Promotion-free capture-language transitions | `CountChessGourionLanguage.hs` and the generator in `CountChessDirect.hs` | Primitive tests and complete class-set comparison for all materials through four losses and four selected materials through seven |
| Conditional join on the sixteen-pawn domain | `CountChessJoint.hs` | Guard tests and independent correction calculation |
| Finite realization, closure, and conditional-join examples | `verify_constraint_systems.py` | Exhaustive finite fixtures, not substitutes for the general proofs |
| Final ordinary-position count | `publication/joint_constraint_counts.json` | All five components compared with frozen pre-refactor results |
| Bishop square-color refinement | `publication/joint_square_color_counts.json` | Complete scalar marginals and independently enumerated inventory completions |

`Material`, `CaptureCounts`, and `CountComponents` name the coordinates used
by the joint counter. Its two disjoint summands are positions outside the
capture condition's applicability domain and accepted positions inside it.
Historical 25/26-man corrections are not inputs to this calculation or to
the full capture-language generator. Older diagnostic entrypoints remain in
`CountChessDirect.hs`; they are not the current reproduction interface.

The generators implement relaxed capture transitions and deterministic
assignment tabulation. A tabulation step processes squares or files; it is
not a chess move. The package does not enumerate legal chess histories or
claim to implement a complete FIDE move engine. The paper's coverage proofs
connect the accepted observation conditions to its chess transition model.

### Optional Bishop Square-Color Refinement

`countJoint` retains the scalar model and its frozen result. `countJointWith`
selects either `UnrestrictedBishops` or `SquareColorBishops table`. The latter
requires two surviving bishops of one color to occupy opposite square colors,
only on the sixteen-pawn branch, where promotions are impossible. Positions
outside that branch are unchanged. This is not the entirety of Gourion's
non-pawn geometry or a general promoted-bishop condition.

Both policies use `foldGourionSymbolic16`, `gourionJointTotalsBy`, and
`gourionCompletionWeight`; neither the capture transitions nor the inventory
enumeration is duplicated. `IgnoreSquareColors` has a single color bin and
retains the original scalar state size. `RetainSquareColors` also records
the number of pawn-occupied light squares. Forgetting this coordinate must
recover both saved scalar counts for every material: ordinary pawn layouts
and canonical White-double-step en-passant targets.

Completion weights choose bishop squares first and use the same exact
non-bishop inventory polynomials for the remaining pieces. Actual castling
right masks select a-file and h-file home rooks separately; bit 0 selects a
and bit 1 selects h. A nonempty mask also fixes the home king. En-passant
reserves the origin and transit squares, one light and one dark. No balanced
square-color estimate or extra bishop-identity multiplicity is introduced.

The separate `gourion_square_colors16_14.txt` format records the version,
capture range, materials, and light-square histograms. Loading rejects missing
or duplicate rows, invalid bins, inconsistent ordinary color reversal, and
scalar-marginal mismatches. A pilot checkpoint cannot be loaded as a complete
table. The original checkpoints and `joint_constraint_counts.json` are not
overwritten by the refined path.

Optional make targets are `pilot-square-colors` (zero or one non-pawn loss,
saved under `.build/`), `regenerate-square-colors` (all 64 materials), and
`reproduce-square-colors` (weights an already complete table and writes
`joint_square_color_counts.json`). Normal `check` tests and reproduces both
policies from the supplied complete tables without regenerating those tables.
The refined table contains all 64 materials and 1,088 light-square bins.
Small-board exhaustive layouts, independent bishop-square choices, all 1,152
legacy completion weights, and the full-board zero-loss polynomial
`(3 + 9z + 3z^2)^8` test the shared implementation.

`resume-square-colors` validates a saved partial full-range checkpoint, including
its scalar marginals, then reconstructs the capture frontier and skips its
completed material counts. Partial checkpoints are never accepted for final
weighting. `regenerate-square-colors` starts a fresh computation. An earlier
full run exceeded a 768-MiB heap after 31 cases; those cases were saved.

The successful resumed run used GHC 9.10.3, an 8-GiB container, zero swap, a
two-CPU ceiling, a 4-GiB Haskell heap, and a 7-GiB address-space limit for
generation. It took 6,990.997 seconds including compilation, tests, frontier
reconstruction, the remaining 33 material rows, and final weighting. The
first attempt took 846.299 seconds and supplied the 31 retained rows; neither
measurement is a fresh end-to-end generation timing. The successful run used
`GHCFLAGS='-O2 -Wall -Wextra -Wno-unused-imports -rtsopts'`,
`HALL_LIMIT='timeout 6900s prlimit --as=7516192768 --'`, and
`RTS='+RTS -M4g -RTS'`. These overrides do not replace the outer resource guard.

An independent binomial-inventory calculation agrees with all four completion
components and the derived position count. It also verifies all scalar
marginals, file reflection, ordinary rank/color reversal, unchanged seed
rows, and the unchanged branch outside the sixteen-pawn domain.

`verify_constraint_systems.py` reproduces the completion calculation without
the Haskell inventory polynomials. Its generated
`publication/constraint_systems_verification.json` contains `square_colors`:
the two sixteen-pawn totals, their exact decrement, and a `branches` table
indexed by material, both actual castling-right sets, and both bishop counts.
Each row records unrestricted and color-restricted completions with no target,
a White-double-step target, and a Black-double-step target. The position sum
is `2*noep + white_ep + black_ep`; the two EP counts need not agree within one
material/rights branch. They agree after summing all branches. Rows with no
unrestricted positions are omitted. The checker also exhaustively enumerates
disjoint bishop subsets on boards with zero through six free squares, checking
252 color-split/bishop-count cases. This is an executable audit, not a Lean
certificate or a regeneration of the input histograms.

### Minimum-Cost Origin Refinement

`CountChessJoint.minimumOriginCaptureCost` minimizes the total absolute file
displacement over injective assignments of surviving pawns to compatible
origin files. Files and strip ranks are zero-based: on an 8-by-8 board,
`(0,0)` is a2 and `(7,5)` is h7. White compatibility requires displacement
at most the strip rank; Black compatibility uses five minus that rank.
The dynamic program stores the minimum cost for each used-origin mask.
It merges assignment witnesses by minimum, not by adding their counts.
Invalid coordinates, duplicate squares, and impossible injections return
`Nothing`. `acceptsOriginCaptureBudget` also checks joint occupancy and the
material totals, then compares each cost with the opposing side's losses.
Non-pawn totals include the kings, which cannot be captured.

`originCostPawnTable` tabulates both colors jointly, file by file, preserving
both cost vectors until the last file. Its keys are White and Black pawn
counts, opposed files, and the two minimum costs. Existing ternary file
patterns enforce shared occupancy and the canonical en-passant branch.
`originCostWeights` applies the costs to the existing exact non-pawn and
castling completion kernel; the historical capture-cost slots carry these
minima directly, without substituting a stacking approximation.

This is a refinement prototype, not an input to the reported bound. The
saved three-coordinate pawn tables have forgotten the information needed
to recover these cost distributions. Full-board regeneration and a product
with the capture-language recognizer on its sixteen-pawn domain are still
needed to count the refined joint model. The filter alone is not a test for
chess reachability or for the full pawn-history model.

`check-joint` compares minimum costs with exhaustive origin injections;
compares small two-color tables with independent square-subset enumeration;
checks their cost-forgetting marginals against the existing origin tables;
and verifies opposite-color victim budgets, the separating diagram, all
eight en-passant targets with one pawn per color, and non-pawn completion
weights against explicit material enumeration. These checks do not claim a
completed eight-pawns-per-color table or a Lean certification of this code.

## Verify the Supplied Counts

Requirements: a 64-bit Linux environment, GHC (the original full run used
9.0.2), Python 3.10+, GNU Make/coreutils, and util-linux. Haskell dependencies
are `base`, `array`, `containers`, `mtl`, `directory`, `filepath`, and `process`.
There are no pip dependencies, automatic downloads, or Lean requirements.

From the extracted root:

```sh
make -C combinatorics/chess check
```

This compiles and tests the current kernels, recomputes both final bounds from
supplied exact tables, and runs the independently structured Python verifier.
It does not regenerate the large pawn tables. `make ... reproduce` performs
only the final weighting; `make ... check-joint` tests model and input contracts.
Every documented path checks source hashes before and after execution.

The original ordinary-position bound is
`8601970244890822484211650152193860503680739722`.
With the bishop square-color refinement, it is
`8601970244773709812126294382420647561441223942`.
The refinement removes `117112672085355769773212942239515780` positions,
or approximately 54.5876% of the sixteen-pawn branch but only
`1.36146e-9` percent of the overall bound. Its refined diagram count is
`4256224655533548654824760782701836047194671836`.
The count is exact for the stated constraint system, not for chess reachability.
The independent verifier retains the earlier subtraction-based calculation,
whereas the new driver sums the two disjoint applicability domains.

The independent verifier enumerates final visible inventories, groups their
integer ordering counts, and selects disjoint squares with successive binomial
coefficients. It compares each completion weight emitted by the production
driver in `publication/budget_completion_weights.txt` and reweights all twenty
origin tables, including the general promotion-allowing baseline and both
single-color and simultaneous failure terms. This generated diagnostic is not
a frozen input. `make ... check-capture-recurrence` separately compares complete
word sets for every sixteen-pawn material through four captures, before and
after the shared frontier's final compaction. It also compares the complete
sets at losses (White, Black) of `(1,4)`, `(0,5)`, `(0,6)` and `(0,7)`.
The mixed case combines predecessors from both colors. The one-sided chain
reaches a full six-pawn file at loss six and exercises the file capacity on
the next capture. These checks run separately from full table regeneration.

## Regenerate the Tables

The archive's `release.verify(path, full=True)` API extracts a disposable copy,
regenerates all twenty origin tables and all sixty-four capture-material rows,
compares the origin coefficients with the supplied tables, and runs the same
verification. Capture-table bytes and the final count must reproduce exactly;
origin records may differ only in elapsed-time metadata. No historical pilot
reports are required. Compilation and regeneration stay inside the caller's
resource scope, with no nested guard or network access.
To regenerate the square-color histogram as well, use
`release.verify(path, full=True, full_square_colors=True)`. To check only
the histogram against the supplied scalar marginals, use
`release.verify(path, full_square_colors=True)`. Each selected capture
generator starts with its output file absent. Before reweighting, the
verifier compares the entire regenerated file to the archived bytes,
including all 64 material rows and all 1,088 bins for square colors.
The receipt records the archive hash and which regenerations ran.

In a fresh extracted copy, `make -C combinatorics/chess regenerate-capture`
recomputes the full capture table and generates missing origin tables. The
existing source-bound origin checkpoints are reused unless absent. Therefore
that command alone is not a claim to have regenerated every origin table.

The prior serial capture run took 1,235.999 seconds with GHC 9.0.2 and used
782 MiB total runtime memory. That is a historical measurement, not a timing
for this refactoring. The make defaults are a 2-GiB address-space limit
and a 768-MiB Haskell heap. For `regenerate-square-colors`, including in
older archives, the verifier uses `RTS='+RTS -M4g -RTS'` and
`HALL_LIMIT='timeout 14400s prlimit --as=12884901888 --'`. Use these
overrides for standalone fresh square-color generation. The 12-GiB virtual
address-space ceiling accommodates the GHC 9.4 Linux runtime's heap
reservation. Run this check with an 8-GiB memory limit and zero swap
under the host resource scheduler.

## Scope and Provenance

`SOURCES.sha256` identifies the included source bytes, whose hashes the
independent verifier checks. Its `source_provenance` report distinguishes
those verified hashes from recorded historical producer claims and reports
whether each claim matches the included bytes. The recorded historical
producer hash for `CountChessDirect.hs` differs from the included source.
Confirming which source ran historically would require evidence from that
execution. The report records `historical_execution_verified` as false.

A fresh run with GHC 9.4.7 reproduced both ordinary-position bounds for
commit `06856ca5feb0ca2ee102cc64d1b31240f1e577ce` (archive SHA-256
`7de6dbca533f34239f31828b29c2aa542d90efd636edbc7e3afa1ff99e515831`).
The archive's `full=True` check reproduced all 20 origin tables
coefficientwise and the 64-row scalar capture table byte for byte. Running
`full_square_colors=True` from verifier commit
`3ec17d133862395a6f122948a016bef5ebb1a702` on the same archive regenerated
all 1,088 square-color bins and reproduced the complete table byte for byte.

`MANIFEST.json` identifies every archived byte. The archive builder retains its historical
`private_review_snapshot` marker: it performs no upload or release operation,
and its authorization field is not an access-control or licensing condition.
The public Git commit identifies this review version; no release tag is claimed.
The package builder is `release.build(destination)`; it reads an explicit
chess-only allowlist, omits Git history, and produces deterministic archives.
The archive inspector checks the complete single-member gzip stream and tar
terminator, rejecting trailing payloads as well as unlisted members. Archive
construction uses an exclusively allocated temporary file and atomic replacement.
Inspection bounds compressed input at 16 MiB, decoded output at 64 MiB, and each
member at 16 MiB; member identities and counts are checked during traversal.
The verification receipt hashes the same immutable compressed bytes that were
inspected and extracted, even if the input pathname is replaced during a run.
The isolated verifier clears inherited Make control variables so dry-run,
touch, or ignore-error settings cannot silently skip verification. It also pins
Make's `PYTHON` to its own running interpreter in every verification stage;
an inherited `PYTHON=true` cannot turn Python checks into successful no-ops.
Saved pawn tables must match their requested board size, pawn limit, branch,
exclusion, and recorded producer identity before their coefficients are combined.
Each key must be a unique integer triple `(w,b,o)` with `0 <= w,b <= 8` and
`0 <= o <= min(w,b)`; each coefficient must be a nonnegative integer.

The saved historical reports are regression evidence, not dependencies on
the earlier sequence of discoveries. The tests preserve the McDonagh
duplicate-intersection example and finite capture-class witnesses. These
checks do not certify every upstream routine, every written proof, or the
FIDE encoding. The general proofs remain in the self-contained manuscript.
The manuscript's formalization account describes a separate Lean development.
Retained receipts cover general counting theorems, the concrete symbolic
specification, production recognizers and completion weights, and the complete
inventory/opposition baseline. The origin-restricted joint tables, remaining
capture-class evaluations, and final refined numerical aggregate still have
outstanding cardinality certificates. Those proof sources and receipts remain
outside this numerical snapshot; a separately scoped formal-proof supplement
must accompany any submission that promises their availability. Passing the
numerical checks above is not a Lean certificate, and no whole-paper Lean
certification is claimed here.
