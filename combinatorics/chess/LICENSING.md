# Chess Counting Software License

Classification: license grant and project decision.

Copyright (c) 2026 Michael Spece.

The original copyrightable contributions in the software and reproduction
documentation listed below
are licensed under the GNU General Public License, version 3 only
(`SPDX-License-Identifier: GPL-3.0-only`), not "version 3 or any later version".
The complete, unmodified license text is in [COPYING](COPYING).

This program is distributed in the hope that it will be useful, but WITHOUT
ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
FITNESS FOR A PARTICULAR PURPOSE. See the GNU General Public License for
the precise terms.

## Covered Software

Paths are relative to the Mathematics repository or the submission archive:

- `combinatorics/__init__.py`
- `combinatorics/chess/__init__.py`
- `combinatorics/chess/CountChessDirect.hs`
- `combinatorics/chess/CountChessJoint.hs`
- `combinatorics/chess/CountChessJointTest.hs`
- `combinatorics/chess/CountChessPawnExclusions.hs`
- `combinatorics/chess/CountChessPawnExclusionsTest.hs`
- `combinatorics/chess/CountChessGourionLanguage.hs`
- `combinatorics/chess/CountChessGourionLanguageTest.hs`
- `combinatorics/chess/count_chess.py`, subject to the third-party notice below
- `combinatorics/chess/verify_constraint_systems.py`
- `combinatorics/chess/release.py`
- `combinatorics/chess/test_release.py`
- `combinatorics/chess/Makefile`
- `combinatorics/chess/REPRODUCTION.md`, also exported as the archive's
  top-level `README.md`

This scoped grant is not a project-wide license for Mathematics. It does
not license the manuscript, internal notes, a separate Lean supplement, or
unrelated software. It makes no claim of copyright in mathematical facts
or algorithms.

## Third-Party Material

The historical reproduction branch in `count_chess.py` ports John Tromp's
`CountChess.hs`. Those upstream portions retain their MIT terms and
Copyright (c) 2021 John Tromp. The complete notice is preserved unchanged in
[ChessPositionRanking-MIT.txt](../licenses/ChessPositionRanking-MIT.txt).

GPL-3.0-only applies to the original additions and to distribution of the
combined program; the upstream MIT notice must also be retained. This does
not replace the MIT permissions for the upstream material when used
separately, nor assert ownership of that material.

## Decision

GPL-3.0-only was selected on 2026-10-31 to permit reproducible research and
reuse while requiring reciprocal licensing and corresponding source for
distributed covered derivatives. The license permits commercial use and
private modifications, and includes its stated patent provisions. It does
not require publication of private changes or grant control over independent
implementations of an algorithm.

The manuscript's licensing decision remains separate. This numerical source
is published for review. Review status adds no condition to recipients'
rights under the GPL.
