"""
Count Tromp-style urpositions and direct relaxed chess-position states.

# Design
--------
- The Tromp reproduction branch directly ports John Tromp's `CountChess.hs`.
- The strip and cone branches are direct upper bounds on relaxed ordinary
  position states, not legal-position reachability enumerations.
- Small combinatorial tables are precomputed so the expensive loop follows the
  Haskell program's structure while avoiding repeated Python recursion.
"""

from __future__ import annotations

import math
import unittest
from collections import Counter, defaultdict
from dataclasses import dataclass
from decimal import Decimal, getcontext
from functools import cache
from fractions import Fraction


# S. Chinchalkar, ICGA Journal 19(3), 1996, doi:10.3233/ICG-1996-19305.
PUBLISHED_CHINCHALKAR_POSITION_BOUND = Decimal("1.77894e46")
TROMP_REPORTED_POSITION_COUNT = (
    8726713169886222032347729969256422370854716254
)
EXPECTED_PHYSICAL_ARRANGEMENT_COUNT = (
    1258988775857777315675848578136445273370640979406179817
)
EXPECTED_CASTLING_AWARE_PHYSICAL_ARRANGEMENT_COUNT = (
    1261361805925831154272594303468941638871422366953798390
)
EXPECTED_PAWN_COUNT_BUDGET_DIAGRAM_BOUND = (
    23937533792747905898433845980097921846050276105440
)
EXPECTED_PAWN_COUNT_BUDGET_EN_PASSANT_STATE_BOUND = (
    153524543894973791654723904685898450782703061152
)
EXPECTED_CASTLING_ANNOTATED_PAWN_COUNT_BUDGET_DIAGRAM_BOUND = (
    24029216450288956527327591406613187624137546113053
)
EXPECTED_CASTLING_ANNOTATED_PAWN_COUNT_BUDGET_EN_PASSANT_STATE_BOUND = (
    154152597768143510774404229679385790330168004320
)
EXPECTED_PAWN_COUNT_BUDGET_POSITION_BOUND = (
    48366738096114200076203991272585146828935428234746
)
EXPECTED_NON_OPPOSED_FILE_CAPTURE_DIAGRAM_BOUND = (
    13680783899030419909195163054424496159924643040
)
EXPECTED_NON_OPPOSED_FILE_CAPTURE_EN_PASSANT_STATE_BOUND = (
    118110671576578075492499643383430603440723552
)
EXPECTED_CASTLING_ANNOTATED_NON_OPPOSED_FILE_CAPTURE_DIAGRAM_BOUND = (
    13724613181464761560737776750402428397824418037
)
EXPECTED_CASTLING_ANNOTATED_NON_OPPOSED_FILE_CAPTURE_EN_PASSANT_STATE_BOUND = (
    118512071323211357428329850252962965133990128
)
EXPECTED_NON_OPPOSED_FILE_CAPTURE_POSITION_BOUND = (
    27686250505575945836332213201310782725916816330
)
EXPECTED_ARMY_PAIR_CASES = 25509725
EXPECTED_GUARD_PASSING_ARMY_PAIR_CASES = 20704941
EXPECTED_PAWN_DISTRIBUTION_SUMMATION_TERMS = 36611544
EXPECTED_GROUPED_ARMY_PAIR_CASES = 1252129
EXPECTED_GROUPED_GUARD_PASSING_ARMY_PAIR_CASES = 1195447
EXPECTED_GROUPED_PAWN_DISTRIBUTION_SUMMATION_TERMS = 1784851
CYLINDRICAL_CONE_VALID_ONE_COLOR_PAWN_COUNTS = (
    1,
    48,
    1128,
    17296,
    194572,
    1711936,
    12262928,
    73494096,
    375717654,
)
EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND = (
    24638054863224759979468907632972580027636360704
)
EXPECTED_CASTLING_ANNOTATED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND = (
    24720613530135565549661887390095270779313837377
)
EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND = (
    381256921149950916611850860577660904134983072
)
EXPECTED_CASTLING_ANNOTATED_EN_PASSANT_STATE_BOUND = (
    382632052835673234288272999615519352811982944
)
EXPECTED_CYLINDRICAL_CONE_VALID_POSITION_BOUND = (
    50206491165942477567900320779421580264251640642
)
EXPECTED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND = (
    4146624203560538576940874171988016549647056680
)
EXPECTED_CASTLING_ANNOTATED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND = (
    4160202137290253743011472367638764703285758621
)
EXPECTED_PROMOTION_AWARE_STRIP_EN_PASSANT_STATE_BOUND = (
    29276526270032893340668221424552275310621748
)
EXPECTED_CASTLING_ANNOTATED_PROMOTION_AWARE_STRIP_EN_PASSANT_STATE_BOUND = (
    29378070568110509470805845587185601641811844
)
EXPECTED_PROMOTION_AWARE_STRIP_POSITION_BOUND = (
    8379160415716728504964556426451900609855140930
)
EXPECTED_SAME_CONSTRAINT_DIAGRAM_BOUND = (
    4257746766135666317867459983073019633234774240
)
EXPECTED_SAME_CONSTRAINT_EN_PASSANT_STATE_BOUND = (
    30250603647325020665391890341945559602568672
)
EXPECTED_SAME_CONSTRAINT_CASTLING_DIAGRAM_BOUND = (
    4271686445839170011717507921451551009160078957
)
EXPECTED_SAME_CONSTRAINT_CASTLING_EN_PASSANT_STATE_BOUND = (
    30355520436368278840909677096627223054595288
)
EXPECTED_SAME_CONSTRAINT_POSITION_BOUND = (
    8604083932551076581116835197096356464429348490
)
EXPECTED_COVERAGE_SAFE_EN_PASSANT_STATE_BOUND = (
    30731776674133378491302718052458615889941152
)
EXPECTED_COVERAGE_SAFE_CASTLING_EN_PASSANT_STATE_BOUND = (
    30838370081882580010023047255822531006248316
)
EXPECTED_COVERAGE_SAFE_POSITION_BOUND = (
    8605049631842105183455061937414747080332654546
)
EXPECTED_NO_PROMOTION_DIAGRAM_BOUND = 5776739872449646559210981031202909765056
EXPECTED_MIXED_PROMOTION_AWARE_STRIP_POSITION_BOUND = (
    9085668380251853954599490734508568112195483130
)


@dataclass(frozen=True, order=True, slots=True)
class Army:
    """Describe one side's unfixed army shape."""

    pieces: int
    pawns: int
    promotions: int
    factorial_product: int


@dataclass(frozen=True, slots=True)
class IterationCounts:
    """Count the conceptual top-level loop iterations in `CountChess.hs`."""

    army_pair_cases: int = 0
    guard_passing_army_pair_cases: int = 0
    pawn_distribution_summation_terms: int = 0


@dataclass(frozen=True, slots=True)
class CaseCount:
    """Store one fixed-rook/en-passant case count."""

    fixed_white_rooks: int
    fixed_black_rooks: int
    en_passant: int
    positions: int


@dataclass(frozen=True, slots=True)
class CountResult:
    """Store the full CountChess result and loop counters."""

    case_counts: tuple[CaseCount, ...]
    total_positions: int
    iteration_counts: IterationCounts
    grouped_iteration_counts: IterationCounts | None = None


@dataclass(frozen=True, slots=True)
class ConeBoundResult:
    """Store raw and castling-annotated cone-conditioned bounds."""

    pawn_coefficients: tuple[tuple[int, ...], ...]
    diagram_bound: int
    canonical_en_passant_state_bound: int
    castling_annotated_diagram_bound: int
    castling_annotated_canonical_en_passant_state_bound: int
    enriched_position_bound: int
    tromp_reported_position_count: int


@dataclass(frozen=True, slots=True)
class DiagramBoundResult:
    """Store raw and castling-annotated diagram/state bounds."""

    diagram_bound: int
    canonical_en_passant_state_bound: int
    castling_annotated_diagram_bound: int
    castling_annotated_canonical_en_passant_state_bound: int
    enriched_position_bound: int
    tromp_reported_position_count: int


@dataclass(frozen=True, slots=True)
class TwoColorPawnClass:
    """Store one class in the joint two-color pawn strip table."""

    white_pawns: int
    black_pawns: int
    white_edge_pawns: int
    black_edge_pawns: int
    white_missing_files: int
    black_missing_files: int
    white_stack_captures: int
    black_stack_captures: int
    opposed_files: int
    count: int


@dataclass(frozen=True, slots=True)
class TwoColorEnPassantPawnClass:
    """Store one target-annotated class in the joint pawn-strip table."""

    white_pawns: int
    black_pawns: int
    white_edge_pawns: int
    black_edge_pawns: int
    white_missing_files: int
    black_missing_files: int
    white_stack_captures: int
    black_stack_captures: int
    opposed_files: int
    count: int


@dataclass(frozen=True, slots=True)
class OpposedFilePawnClass:
    """Store pawn counts and the number of files retaining a facing pair."""

    white_pawns: int
    black_pawns: int
    opposed_files: int
    count: int


@dataclass(frozen=True, slots=True)
class GroupedArmy:
    """Describe an army class with a scaled exact coefficient."""

    pieces: int
    pawns: int
    promotions: int
    scaled_coefficient: int


@dataclass(frozen=True, slots=True)
class ArmyGroup:
    """Store grouped army classes sharing one common denominator."""

    armies: tuple[GroupedArmy, ...]
    denominator: int


_CASES = tuple((fwr, fbr, ep) for fwr in range(3) for fbr in range(3) for ep in range(2))
_FACTORIALS = tuple(math.factorial(n) for n in range(65))
_FALLING_POWERS = tuple(
    tuple(math.prod(range(n - k + 1, n + 1)) if k else 1 for k in range(29))
    for n in range(65)
)


def _construct_choose2() -> tuple[tuple[tuple[int, ...], ...], ...]:
    table = [[[0 for _ in range(9)] for _ in range(9)] for _ in range(49)]
    table[0][0][0] = 1
    for n in range(1, 49):
        for k1 in range(9):
            for k2 in range(9):
                if k1 + k2 <= n:
                    table[n][k1][k2] = (
                        table[n - 1][k1 - 1][k2] if k1 > 0 else 0
                    ) + (
                        table[n - 1][k1][k2 - 1] if k2 > 0 else 0
                    ) + table[n - 1][k1][k2]
    return tuple(tuple(tuple(row) for row in plane) for plane in table)


def _construct_mopps() -> tuple[tuple[tuple[int, ...], ...], ...]:
    table = [[[0 for _ in range(9)] for _ in range(33)] for _ in range(9)]
    for n in range(9):
        table[0][0][n] = 1
    for n in range(1, 9):
        for p in range(1, 9):
            for s in range(33):
                table[p][s][n] = table[p][s][n - 1] + sum(
                    (5 - i) * table[p - 1][s - i][n - 1]
                    for i in range(min(s, 4) + 1)
                )
    return tuple(tuple(tuple(row) for row in plane) for plane in table)


def _construct_edge_aware_stacking_pawn_table() -> tuple[tuple[tuple[int, ...], ...], ...]:
    table = [[[0 for _ in range(16)] for _ in range(9)] for _ in range(9)]
    table[0][0][0] = 1
    for file_ in range(8):
        is_edge_file = file_ in (0, 7)
        next_table = [[[0 for _ in range(16)] for _ in range(9)] for _ in range(9)]
        for pawns in range(9):
            for edge_pawns in range(9):
                for captures in range(16):
                    count = table[pawns][edge_pawns][captures]
                    if count == 0:
                        continue
                    for file_pawns in range(min(6, 8 - pawns) + 1):
                        capture_cost = (
                            edge_stacking_capture_cost(file_pawns)
                            if is_edge_file
                            else stacking_capture_cost(file_pawns)
                        )
                        next_captures = captures + capture_cost
                        if next_captures > 15:
                            continue
                        next_edge_pawns = (
                            edge_pawns + file_pawns if is_edge_file else edge_pawns
                        )
                        next_table[pawns + file_pawns][next_edge_pawns][
                            next_captures
                        ] += count * math.comb(6, file_pawns)
        table = next_table
    return tuple(tuple(tuple(row) for row in plane) for plane in table)


def _construct_two_color_stacking_pawn_table() -> tuple[TwoColorPawnClass, ...]:
    table: Counter[tuple[int, int, int, int, int, int, int, int, int]] = Counter()
    table[(0, 0, 0, 0, 0, 0, 0, 0, 0)] = 1
    for file_ in range(8):
        is_edge_file = file_ in (0, 7)
        next_table: Counter[
            tuple[int, int, int, int, int, int, int, int, int]
        ] = Counter()
        for (
            white_pawns,
            black_pawns,
            white_edge_pawns,
            black_edge_pawns,
            white_missing_files,
            black_missing_files,
            white_captures,
            black_captures,
            opposed_files,
        ), count in table.items():
            for file_white_pawns in range(min(6, 8 - white_pawns) + 1):
                max_file_black_pawns = min(6 - file_white_pawns, 8 - black_pawns)
                for file_black_pawns in range(max_file_black_pawns + 1):
                    white_capture_cost = (
                        edge_stacking_capture_cost(file_white_pawns)
                        if is_edge_file
                        else stacking_capture_cost(file_white_pawns)
                    )
                    black_capture_cost = (
                        edge_stacking_capture_cost(file_black_pawns)
                        if is_edge_file
                        else stacking_capture_cost(file_black_pawns)
                    )
                    next_white_captures = white_captures + white_capture_cost
                    next_black_captures = black_captures + black_capture_cost
                    if next_white_captures > 15 or next_black_captures > 15:
                        continue
                    file_count = (
                        math.comb(6, file_white_pawns)
                        * math.comb(6 - file_white_pawns, file_black_pawns)
                    )
                    non_opposed_file_count = (
                        math.comb(6, file_white_pawns + file_black_pawns)
                        if file_white_pawns and file_black_pawns
                        else file_count
                    )
                    opposed_file_count = file_count - non_opposed_file_count
                    next_white_edge_pawns = (
                        white_edge_pawns + file_white_pawns
                        if is_edge_file
                        else white_edge_pawns
                    )
                    next_black_edge_pawns = (
                        black_edge_pawns + file_black_pawns
                        if is_edge_file
                        else black_edge_pawns
                    )
                    next_white_missing_files = white_missing_files + (
                        1 if file_white_pawns == 0 else 0
                    )
                    next_black_missing_files = black_missing_files + (
                        1 if file_black_pawns == 0 else 0
                    )
                    base_state = (
                        white_pawns + file_white_pawns,
                        black_pawns + file_black_pawns,
                        next_white_edge_pawns,
                        next_black_edge_pawns,
                        next_white_missing_files,
                        next_black_missing_files,
                        next_white_captures,
                        next_black_captures,
                    )
                    if non_opposed_file_count:
                        next_table[base_state + (opposed_files,)] += (
                            count * non_opposed_file_count
                        )
                    if opposed_file_count:
                        next_table[base_state + (opposed_files + 1,)] += (
                            count * opposed_file_count
                        )
        table = next_table
    return tuple(
        TwoColorPawnClass(
            white_pawns=white_pawns,
            black_pawns=black_pawns,
            white_edge_pawns=white_edge_pawns,
            black_edge_pawns=black_edge_pawns,
            white_missing_files=white_missing_files,
            black_missing_files=black_missing_files,
            white_stack_captures=white_captures,
            black_stack_captures=black_captures,
            opposed_files=opposed_files,
            count=count,
        )
        for (
            white_pawns,
            black_pawns,
            white_edge_pawns,
            black_edge_pawns,
            white_missing_files,
            black_missing_files,
            white_captures,
            black_captures,
            opposed_files,
        ), count in sorted(table.items())
    )


_ORDINARY_FILE = 0
_EN_PASSANT_TARGET_FILE = 1
_EN_PASSANT_ADJACENT_FILE = 2
_EMPTY_SQUARE = 0
_WHITE_PAWN = 1
_BLACK_PAWN = 2


def _file_has_opposed_pawns(assignment: tuple[int, ...] | list[int]) -> bool:
    """Return whether a white pawn remains below a black pawn on one file."""

    white_ranks = (
        rank for rank, occupant in enumerate(assignment) if occupant == _WHITE_PAWN
    )
    black_ranks = tuple(
        rank for rank, occupant in enumerate(assignment) if occupant == _BLACK_PAWN
    )
    return any(
        white_rank < black_rank
        for white_rank in white_ranks
        for black_rank in black_ranks
    )


@cache
def _strip_file_options(
    file_kind: int,
) -> tuple[tuple[int, int, bool, bool, int], ...]:
    """Return grouped six-square assignments for one en-passant file role."""

    if file_kind not in (
        _ORDINARY_FILE,
        _EN_PASSANT_TARGET_FILE,
        _EN_PASSANT_ADJACENT_FILE,
    ):
        raise ValueError("unknown pawn-strip file kind")

    options: Counter[tuple[int, int, bool, bool]] = Counter()
    for encoded_assignment in range(3**6):
        remainder = encoded_assignment
        assignment = []
        for _ in range(6):
            assignment.append(remainder % 3)
            remainder //= 3

        if file_kind == _EN_PASSANT_TARGET_FILE and (
            assignment[0] != _EMPTY_SQUARE
            or assignment[1] != _EMPTY_SQUARE
            or assignment[2] != _WHITE_PAWN
        ):
            continue

        white_pawns = assignment.count(_WHITE_PAWN)
        black_pawns = assignment.count(_BLACK_PAWN)
        has_capturer = (
            file_kind == _EN_PASSANT_ADJACENT_FILE
            and assignment[2] == _BLACK_PAWN
        )
        opposed = _file_has_opposed_pawns(assignment)
        options[white_pawns, black_pawns, has_capturer, opposed] += 1

    return tuple(
        (white_pawns, black_pawns, has_capturer, opposed, multiplicity)
        for (
            white_pawns,
            black_pawns,
            has_capturer,
            opposed,
        ), multiplicity in sorted(options.items())
    )


@cache
def _tromp_support_file_options(
    file_kind: int,
) -> tuple[tuple[int, int, bool, bool, bool, int], ...]:
    """Group file assignments by Tromp's special-file witness support."""

    if file_kind not in (
        _ORDINARY_FILE,
        _EN_PASSANT_TARGET_FILE,
        _EN_PASSANT_ADJACENT_FILE,
    ):
        raise ValueError("unknown pawn-strip file kind")

    options: Counter[tuple[int, int, bool, bool, bool]] = Counter()
    for encoded_assignment in range(3**6):
        remainder = encoded_assignment
        assignment = []
        for _ in range(6):
            assignment.append(remainder % 3)
            remainder //= 3

        if file_kind == _EN_PASSANT_TARGET_FILE and (
            assignment[0] != _EMPTY_SQUARE
            or assignment[1] != _EMPTY_SQUARE
            or assignment[2] != _WHITE_PAWN
        ):
            continue

        occupied = tuple(
            (rank, occupant)
            for rank, occupant in enumerate(assignment)
            if occupant != _EMPTY_SQUARE
        )
        opposing_pairs = tuple(
            (lower_rank, upper_rank)
            for (
                lower_rank,
                lower_occupant,
            ), (
                upper_rank,
                upper_occupant,
            ) in zip(occupied, occupied[1:])
            if lower_occupant == _WHITE_PAWN
            and upper_occupant == _BLACK_PAWN
        )
        has_capturer = (
            file_kind == _EN_PASSANT_ADJACENT_FILE
            and assignment[2] == _BLACK_PAWN
        )
        fixed_opposed = any(
            lower_rank == 2 or upper_rank == 2
            for lower_rank, upper_rank in opposing_pairs
        )
        options[
            assignment.count(_WHITE_PAWN),
            assignment.count(_BLACK_PAWN),
            has_capturer,
            bool(opposing_pairs),
            fixed_opposed,
        ] += 1

    return tuple(
        (
            white_pawns,
            black_pawns,
            has_capturer,
            opposed,
            fixed_opposed,
            multiplicity,
        )
        for (
            white_pawns,
            black_pawns,
            has_capturer,
            opposed,
            fixed_opposed,
        ), multiplicity in sorted(options.items())
    )


_SpecialFileSupport = tuple[bool, bool, bool]
_EMPTY_SPECIAL_FILE_SUPPORT: _SpecialFileSupport = (False, False, False)


def _tromp_en_passant_capacity(
    total_opposed_files: int,
    target_support: _SpecialFileSupport,
    left_support: _SpecialFileSupport,
    right_support: _SpecialFileSupport,
) -> int | None:
    """Return the largest opposed-file witness capacity of an EP state."""

    _, target_opposed, target_fixed_opposed = target_support
    capacities = []
    for has_capturer, capturer_opposed, capturer_fixed_opposed in (
        left_support,
        right_support,
    ):
        if has_capturer:
            capacities.append(
                total_opposed_files
                - int(target_opposed)
                - int(capturer_opposed)
                + int(target_fixed_opposed)
                + int(capturer_fixed_opposed)
            )
    return max(capacities) if capacities else None


def _construct_tromp_image_en_passant_pawn_table_for_target(
    target_file: int,
) -> Counter[tuple[int, int, int]]:
    """Count one target's pawn configurations by maximum witness capacity."""

    if not 0 <= target_file < 8:
        raise ValueError("target_file must lie between 0 and 7")

    special_files = tuple(
        file_
        for file_ in (target_file - 1, target_file, target_file + 1)
        if 0 <= file_ < 8
    )
    ordinary_files = tuple(
        file_ for file_ in range(8) if file_ not in special_files
    )
    support_table: Counter[
        tuple[
            int,
            int,
            int,
            _SpecialFileSupport,
            _SpecialFileSupport,
            _SpecialFileSupport,
        ]
    ] = Counter()
    support_table[
        (
            0,
            0,
            0,
            _EMPTY_SPECIAL_FILE_SUPPORT,
            _EMPTY_SPECIAL_FILE_SUPPORT,
            _EMPTY_SPECIAL_FILE_SUPPORT,
        )
    ] = 1
    for file_ in special_files:
        file_kind = (
            _EN_PASSANT_TARGET_FILE
            if file_ == target_file
            else _EN_PASSANT_ADJACENT_FILE
        )
        next_support_table: Counter[
            tuple[
                int,
                int,
                int,
                _SpecialFileSupport,
                _SpecialFileSupport,
                _SpecialFileSupport,
            ]
        ] = Counter()
        for (
            white_pawns,
            black_pawns,
            opposed_files,
            target_support,
            left_support,
            right_support,
        ), count in support_table.items():
            for (
                file_white_pawns,
                file_black_pawns,
                has_capturer,
                opposed,
                fixed_opposed,
                multiplicity,
            ) in _tromp_support_file_options(file_kind):
                next_white_pawns = white_pawns + file_white_pawns
                next_black_pawns = black_pawns + file_black_pawns
                if next_white_pawns > 8 or next_black_pawns > 8:
                    continue
                option_support = (has_capturer, opposed, fixed_opposed)
                next_target_support = target_support
                next_left_support = left_support
                next_right_support = right_support
                if file_ == target_file:
                    next_target_support = option_support
                elif file_ == target_file - 1:
                    next_left_support = option_support
                else:
                    next_right_support = option_support
                next_support_table[
                    (
                        next_white_pawns,
                        next_black_pawns,
                        opposed_files + int(opposed),
                        next_target_support,
                        next_left_support,
                        next_right_support,
                    )
                ] += count * multiplicity
        support_table = next_support_table

    table: Counter[tuple[int, int, int]] = Counter()
    for (
        white_pawns,
        black_pawns,
        opposed_files,
        target_support,
        left_support,
        right_support,
    ), count in support_table.items():
        capacity = _tromp_en_passant_capacity(
            opposed_files,
            target_support,
            left_support,
            right_support,
        )
        if capacity is not None:
            table[white_pawns, black_pawns, capacity] += count

    for _ in ordinary_files:
        next_table: Counter[tuple[int, int, int]] = Counter()
        for (white_pawns, black_pawns, capacity), count in table.items():
            for (
                file_white_pawns,
                file_black_pawns,
                _,
                opposed,
                multiplicity,
            ) in _strip_file_options(_ORDINARY_FILE):
                next_white_pawns = white_pawns + file_white_pawns
                next_black_pawns = black_pawns + file_black_pawns
                if next_white_pawns > 8 or next_black_pawns > 8:
                    continue
                next_table[
                    next_white_pawns,
                    next_black_pawns,
                    capacity + int(opposed),
                ] += count * multiplicity
        table = next_table
    return table


@cache
def tromp_image_en_passant_pawn_table() -> tuple[OpposedFilePawnClass, ...]:
    """Count each pawn configuration in Tromp's EP witness image once."""

    combined: Counter[tuple[int, int, int]] = Counter()
    for target_file in range(8):
        combined.update(
            _construct_tromp_image_en_passant_pawn_table_for_target(
                target_file,
            )
        )
    return _opposed_file_classes(combined)


def _construct_opposed_file_pawn_table_for_target(
    target_file: int | None,
) -> Counter[tuple[int, int, int]]:
    """Count `(white, black, opposed files)` after fixing an EP target."""

    if target_file is not None and not 0 <= target_file < 8:
        raise ValueError("target_file must be None or lie between 0 and 7")

    table: Counter[tuple[int, int, int, bool]] = Counter()
    table[(0, 0, 0, False)] = 1
    for file_ in range(8):
        if target_file is None:
            file_kind = _ORDINARY_FILE
        elif file_ == target_file:
            file_kind = _EN_PASSANT_TARGET_FILE
        elif abs(file_ - target_file) == 1:
            file_kind = _EN_PASSANT_ADJACENT_FILE
        else:
            file_kind = _ORDINARY_FILE

        next_table: Counter[tuple[int, int, int, bool]] = Counter()
        for (
            white_pawns,
            black_pawns,
            opposed_files,
            has_capturer,
        ), count in table.items():
            for (
                file_white_pawns,
                file_black_pawns,
                file_has_capturer,
                file_is_opposed,
                multiplicity,
            ) in _strip_file_options(file_kind):
                next_white_pawns = white_pawns + file_white_pawns
                next_black_pawns = black_pawns + file_black_pawns
                if next_white_pawns > 8 or next_black_pawns > 8:
                    continue
                next_table[
                    (
                        next_white_pawns,
                        next_black_pawns,
                        opposed_files + int(file_is_opposed),
                        has_capturer or file_has_capturer,
                    )
                ] += count * multiplicity
        table = next_table

    return Counter(
        {
            (white_pawns, black_pawns, opposed_files): count
            for (
                white_pawns,
                black_pawns,
                opposed_files,
                has_capturer,
            ), count in table.items()
            if target_file is None or has_capturer
        }
    )


def _opposed_file_classes(
    table: Counter[tuple[int, int, int]],
) -> tuple[OpposedFilePawnClass, ...]:
    """Convert an opposed-file counter to immutable sorted classes."""

    return tuple(
        OpposedFilePawnClass(
            white_pawns=white_pawns,
            black_pawns=black_pawns,
            opposed_files=opposed_files,
            count=count,
        )
        for (white_pawns, black_pawns, opposed_files), count in sorted(
            table.items()
        )
    )


@cache
def two_color_opposed_file_pawn_table() -> tuple[OpposedFilePawnClass, ...]:
    """Count strip placements by pawn counts and opposed files only."""

    return _opposed_file_classes(
        _construct_opposed_file_pawn_table_for_target(None),
    )


@cache
def two_color_opposed_file_en_passant_pawn_table() -> tuple[
    OpposedFilePawnClass,
    ...,
]:
    """Count canonical EP states after branching on the target file first."""

    combined: Counter[tuple[int, int, int]] = Counter()
    for target_file in range(8):
        combined.update(
            _construct_opposed_file_pawn_table_for_target(target_file),
        )
    return _opposed_file_classes(combined)


@cache
def _construct_two_color_strip_en_passant_pawn_table() -> tuple[
    TwoColorEnPassantPawnClass,
    ...,
]:
    """Construct canonical black-to-move target-annotated strip classes."""

    combined: Counter[
        tuple[int, int, int, int, int, int, int, int, int]
    ] = Counter()
    for target_file in range(8):
        table: Counter[
            tuple[int, int, int, int, int, int, int, int, int, bool]
        ] = Counter()
        table[(0, 0, 0, 0, 0, 0, 0, 0, 0, False)] = 1
        adjacent_files = {target_file - 1, target_file + 1}
        for file_ in range(8):
            is_edge_file = file_ in (0, 7)
            if file_ == target_file:
                file_kind = _EN_PASSANT_TARGET_FILE
            elif file_ in adjacent_files:
                file_kind = _EN_PASSANT_ADJACENT_FILE
            else:
                file_kind = _ORDINARY_FILE
            next_table: Counter[
                tuple[int, int, int, int, int, int, int, int, int, bool]
            ] = Counter()
            for (
                white_pawns,
                black_pawns,
                white_edge_pawns,
                black_edge_pawns,
                white_missing_files,
                black_missing_files,
                white_captures,
                black_captures,
                opposed_files,
                has_capturer,
            ), count in table.items():
                for (
                    file_white_pawns,
                    file_black_pawns,
                    file_has_capturer,
                    file_is_opposed,
                    multiplicity,
                ) in _strip_file_options(file_kind):
                    next_white_pawns = white_pawns + file_white_pawns
                    next_black_pawns = black_pawns + file_black_pawns
                    if next_white_pawns > 8 or next_black_pawns > 8:
                        continue
                    white_capture_cost = (
                        edge_stacking_capture_cost(file_white_pawns)
                        if is_edge_file
                        else stacking_capture_cost(file_white_pawns)
                    )
                    black_capture_cost = (
                        edge_stacking_capture_cost(file_black_pawns)
                        if is_edge_file
                        else stacking_capture_cost(file_black_pawns)
                    )
                    next_table[
                        (
                            next_white_pawns,
                            next_black_pawns,
                            white_edge_pawns
                            + (file_white_pawns if is_edge_file else 0),
                            black_edge_pawns
                            + (file_black_pawns if is_edge_file else 0),
                            white_missing_files
                            + int(file_white_pawns == 0),
                            black_missing_files
                            + int(file_black_pawns == 0),
                            white_captures + white_capture_cost,
                            black_captures + black_capture_cost,
                            opposed_files + int(file_is_opposed),
                            has_capturer or file_has_capturer,
                        )
                    ] += count * multiplicity
            table = next_table

        for state, count in table.items():
            *pawn_statistics, has_capturer = state
            if has_capturer:
                combined[tuple(pawn_statistics)] += count

    return tuple(
        TwoColorEnPassantPawnClass(
            white_pawns=white_pawns,
            black_pawns=black_pawns,
            white_edge_pawns=white_edge_pawns,
            black_edge_pawns=black_edge_pawns,
            white_missing_files=white_missing_files,
            black_missing_files=black_missing_files,
            white_stack_captures=white_captures,
            black_stack_captures=black_captures,
            opposed_files=opposed_files,
            count=count,
        )
        for (
            white_pawns,
            black_pawns,
            white_edge_pawns,
            black_edge_pawns,
            white_missing_files,
            black_missing_files,
            white_captures,
            black_captures,
            opposed_files,
        ), count in sorted(combined.items())
    )


_CHOOSE2 = _construct_choose2()
_MOPPS = _construct_mopps()
_INITIAL_MATCHING_STATE = 1
_FILE_MASK = (1 << 8) - 1


def choose2(n: int, k1: int, k2: int) -> int:
    """
    Count ways to choose two labeled subsets of sizes `k1` and `k2`.

    # Parameters
    ------------
    - `n`: Size of the ambient set.
    - `k1`: Size of the first selected subset.
    - `k2`: Size of the second selected subset.

    # Returns
    ---------
    - `count`: The trinomial coefficient, or zero for impossible inputs.
    """

    if n < 0 or n > 48 or k1 < 0 or k2 < 0 or k1 > 8 or k2 > 8 or k1 + k2 > n:
        return 0
    return _CHOOSE2[n][k1][k2]


def mopps(opposed_files: int, sandwiched_space: int, files: int) -> int:
    """
    Count ways for opposing pawns to sandwich other pawn-space squares.

    # Parameters
    ------------
    - `opposed_files`: Files containing opposing pawns.
    - `sandwiched_space`: Other pawn-space squares sandwiched by those pawns.
    - `files`: Candidate files.

    # Returns
    ---------
    - `count`: Number of file arrangements.
    """

    return _MOPPS[opposed_files][sandwiched_space][files]


def _falling_power(n: int, k: int) -> int:
    """Return `(n)_k`."""

    if k < 0 or k > n:
        return 0
    return _FACTORIALS[n] // _FACTORIALS[n - k]


def stacking_capture_cost(file_pawns: int) -> int:
    """Return the same-file pawn-stacking lower bound."""

    if not 0 <= file_pawns <= 6:
        raise ValueError("file_pawns must lie between 0 and 6")
    return (file_pawns * file_pawns) // 4


def edge_stacking_capture_cost(file_pawns: int) -> int:
    """Return the edge-file pawn-stacking lower bound."""

    if not 0 <= file_pawns <= 6:
        raise ValueError("file_pawns must lie between 0 and 6")
    return file_pawns * (file_pawns - 1) // 2


def minimum_captures_for_non_opposed_files(opposed_files: int) -> int:
    """Return the capture floor forced by files lacking a facing pawn pair."""

    if not 0 <= opposed_files <= 8:
        raise ValueError("opposed_files must lie between 0 and 8")
    return (8 - opposed_files + 1) // 2


@cache
def minimum_required_opposed_files(
    white_pawns: int,
    white_promotions: int,
    black_pawns: int,
    black_promotions: int,
    white_pieces: int,
    black_pieces: int,
    *,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
) -> int | None:
    """Return Tromp's opposed-file minimum, or `None` if promotion is impossible."""

    white_fixed_pieces = fixed_castling_piece_count(white_fixed_rooks)
    black_fixed_pieces = fixed_castling_piece_count(black_fixed_rooks)
    captures = (
        32
        - white_pawns
        - black_pawns
        - white_pieces
        - black_pieces
        - white_fixed_pieces
        - black_fixed_pieces
    )
    white_residual_pawn_tokens = 8 - white_pawns - white_promotions
    black_residual_pawn_tokens = 8 - black_pawns - black_promotions
    if (
        captures < 0
        or white_residual_pawn_tokens < 0
        or black_residual_pawn_tokens < 0
    ):
        return None

    white_unopposed_capacity = (
        black_residual_pawn_tokens + captures - white_promotions
    )
    black_unopposed_capacity = (
        white_residual_pawn_tokens + captures - black_promotions
    )
    if white_unopposed_capacity < 0 or black_unopposed_capacity < 0:
        return None

    white_requirement = max(0, white_pawns - white_unopposed_capacity)
    black_requirement = max(0, black_pawns - black_unopposed_capacity)
    if white_requirement != black_requirement:
        raise AssertionError("color-reversed opposed-file requirements diverged")
    return white_requirement


_EDGE_AWARE_STACKING_PAWN_TABLE = _construct_edge_aware_stacking_pawn_table()
_TWO_COLOR_STACKING_PAWN_TABLE = _construct_two_color_stacking_pawn_table()


def _interval_file_mask(file_: int, radius: int) -> int:
    """Return the file mask for an interval clipped to the board."""

    start = max(0, file_ - radius)
    stop = min(7, file_ + radius)
    mask = 0
    for possible_file in range(start, stop + 1):
        mask |= 1 << possible_file
    return mask


def _pawn_square_neighbor_masks() -> tuple[tuple[int, int], ...]:
    """Return `(white_files, black_files)` masks for the forty-eight pawn squares."""

    return tuple(
        (
            _interval_file_mask(file_, rank - 1),
            _interval_file_mask(file_, 6 - rank),
        )
        for rank in range(1, 7)
        for file_ in range(8)
    )


@cache
def _advance_matching_state(matching_state: int, compatible_files: int) -> int:
    r"""
    Add one pawn with `compatible_files` to a matching-state bitset.

    A matching state is a bitset over the \(2^8\) original-file masks that can
    support an injective assignment of the pawns already selected.
    """

    advanced = 0
    remaining_states = matching_state
    while remaining_states:
        state_bit = remaining_states & -remaining_states
        occupied_files = state_bit.bit_length() - 1
        available_files = compatible_files & ~occupied_files & _FILE_MASK
        while available_files:
            file_bit = available_files & -available_files
            advanced |= 1 << (occupied_files | file_bit)
            available_files ^= file_bit
        remaining_states ^= state_bit
    return advanced


def _matching_state_pawn_count(matching_state: int) -> int:
    """Return the pawn count encoded by a nonempty matching state."""

    state_bit = matching_state & -matching_state
    return (state_bit.bit_length() - 1).bit_count()


@cache
def cone_pawn_coefficients() -> tuple[tuple[int, ...], ...]:
    r"""
    Count a file-distinguished cone-valid pawn-arrangement upper bound.

    The table counts injective assignments from same-color pawns to compatible
    original files.  Final pawn arrangements with multiple compatible
    assignments are therefore counted multiple times, so the result is an
    upper bound for the final-arrangement coefficients
    \(P_{w,b}^{\mathrm{cone}}\).

    # Returns
    ---------
    - `coefficients`: A \(9\times9\) table whose `[w][b]` entry is
      the file-distinguished overcount for \(w\) white pawns and \(b\) black
      pawns.
    """

    states: dict[int, int] = {0: 1}
    for white_files, black_files in _pawn_square_neighbor_masks():
        next_states: defaultdict[int, int] = defaultdict(int)
        for origin_state, count in states.items():
            next_states[origin_state] += count

            available_white_files = white_files & ~origin_state & _FILE_MASK
            while available_white_files:
                file_bit = available_white_files & -available_white_files
                next_states[origin_state | file_bit] += count
                available_white_files ^= file_bit

            black_origin_files = black_files << 8
            available_black_files = black_origin_files & ~origin_state
            while available_black_files:
                file_bit = available_black_files & -available_black_files
                next_states[origin_state | file_bit] += count
                available_black_files ^= file_bit
        states = dict(next_states)

    coefficients = [[0 for _ in range(9)] for _ in range(9)]
    for origin_state, count in states.items():
        white_pawns = (origin_state & _FILE_MASK).bit_count()
        black_pawns = (origin_state >> 8).bit_count()
        coefficients[white_pawns][black_pawns] += count
    return tuple(tuple(row) for row in coefficients)


def _multiply_polynomials(
    left: tuple[Fraction, ...],
    right: tuple[Fraction, ...],
) -> tuple[Fraction, ...]:
    """Multiply two ordinary polynomials with exact rational coefficients."""

    product = [Fraction(0) for _ in range(len(left) + len(right) - 1)]
    for left_degree, left_coefficient in enumerate(left):
        for right_degree, right_coefficient in enumerate(right):
            product[left_degree + right_degree] += (
                left_coefficient * right_coefficient
            )
    return tuple(product)


def _sum_polynomials(polynomials: tuple[tuple[Fraction, ...], ...]) -> tuple[Fraction, ...]:
    """Sum ordinary polynomials with exact rational coefficients."""

    degree_count = max(len(polynomial) for polynomial in polynomials)
    total = [Fraction(0) for _ in range(degree_count)]
    for polynomial in polynomials:
        for degree, coefficient in enumerate(polynomial):
            total[degree] += coefficient
    return tuple(total)


def fixed_castling_piece_count(fixed_rooks: int) -> int:
    """Return the king and original rooks fixed by one color's rights."""

    if not 0 <= fixed_rooks <= 2:
        raise ValueError("fixed_rooks must lie between 0 and 2")
    return fixed_rooks + int(fixed_rooks > 0)


@cache
def one_color_physical_arrangement_polynomial(
    fixed_rooks: int,
) -> tuple[Fraction, ...]:
    r"""
    Return the residual one-color EGF after fixing castling pieces.

    # Parameters
    ------------
    - `fixed_rooks`: Number of original rooks fixed on castling home squares.

    # Returns
    ---------
    - `polynomial`: Coefficients of \(A_r(x)\), indexed by residual pieces.
    """

    fixed_castling_piece_count(fixed_rooks)

    singleton_factor = (Fraction(1), Fraction(1))
    doubleton_factor = (Fraction(1), Fraction(1), Fraction(1, 2))
    pawn_factor = tuple(
        Fraction(5**pawns, _FACTORIALS[pawns]) for pawns in range(9)
    )
    remaining_rook_factor = tuple(
        Fraction(1, _FACTORIALS[rooks]) for rooks in range(3 - fixed_rooks)
    )

    factors = [singleton_factor]
    if fixed_rooks == 0:
        factors.append(singleton_factor)
    factors.extend(
        (
            remaining_rook_factor,
            doubleton_factor,
            doubleton_factor,
            pawn_factor,
        )
    )

    polynomial = (Fraction(1),)
    for factor in factors:
        polynomial = _multiply_polynomials(polynomial, factor)
    return polynomial


@cache
def physical_arrangement_count_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    r"""
    Count residual arrangements after fixing each color's castling pieces.

    A positive fixed-rook count also fixes that color's original king.  The
    result does not include the multiplicity for choosing which rook is fixed.

    # Parameters
    ------------
    - `white_fixed_rooks`: White original rooks fixed on their home squares.
    - `black_fixed_rooks`: Black original rooks fixed on their home squares.

    # Returns
    ---------
    - `count`: Exact number of residual physical arrangements.
    """

    white_polynomial = one_color_physical_arrangement_polynomial(
        white_fixed_rooks
    )
    black_polynomial = one_color_physical_arrangement_polynomial(
        black_fixed_rooks
    )
    fixed_squares = fixed_castling_piece_count(
        white_fixed_rooks
    ) + fixed_castling_piece_count(black_fixed_rooks)
    available_squares = 64 - fixed_squares
    joint_polynomial = _multiply_polynomials(
        white_polynomial,
        black_polynomial,
    )
    count = sum(
        coefficient * _falling_power(available_squares, pieces)
        for pieces, coefficient in enumerate(joint_polynomial)
    )
    if count.denominator != 1:
        raise ArithmeticError("physical arrangement EGF did not yield an integer")
    return count.numerator


@cache
def physical_arrangement_count() -> int:
    """Return the exact physical-arrangement count without state annotations."""

    return physical_arrangement_count_for_fixed_rooks(0, 0)


@cache
def castling_aware_physical_arrangement_count() -> int:
    """Return the exact count of physical arrangement/castling-right pairs."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * physical_arrangement_count_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


def one_color_edge_aware_stacking_pawn_table() -> tuple[
    tuple[tuple[int, ...], ...],
    ...,
]:
    r"""
    Count one-color strip pawn arrangements by pawns, edge pawns, and captures.

    Edge files use the triangular stacking lower bound; non-edge files use the
    interior-file relaxation.
    """

    return _EDGE_AWARE_STACKING_PAWN_TABLE


def two_color_stacking_pawn_table() -> tuple[TwoColorPawnClass, ...]:
    """
    Return joint two-color pawn strip classes with square conflicts excluded.

    Each file is counted by assignments of its six pawn-strip squares to
    empty, white, or black.  The capture coordinates sum the per-file
    same-color stacking lower bounds.
    """

    return _TWO_COLOR_STACKING_PAWN_TABLE


def two_color_strip_en_passant_pawn_table() -> tuple[
    TwoColorEnPassantPawnClass,
    ...,
]:
    """
    Return canonical target-annotated joint pawn-strip classes.

    The target file is part of the counted state.  The moved white pawn is on
    rank four, its origin and target squares are empty, and at least one black
    pawn can capture it.  A target with two capturers is counted once.
    """

    return _construct_two_color_strip_en_passant_pawn_table()


@cache
def one_color_stacking_pawn_table() -> tuple[tuple[int, ...], ...]:
    r"""
    Count one-color strip pawn arrangements by pawn count and captures.

    This is the edge-aware table projected by forgetting the edge-pawn count.
    """

    table = [[0 for _ in range(16)] for _ in range(9)]
    for pawns, edge_plane in enumerate(one_color_edge_aware_stacking_pawn_table()):
        for capture_row in edge_plane:
            for captures, count in enumerate(capture_row):
                table[pawns][captures] += count
    return tuple(tuple(row) for row in table)


@cache
def one_color_promotion_aware_pawn_table() -> tuple[
    tuple[tuple[tuple[int, ...], ...], ...],
    ...,
]:
    r"""
    Count one-color strip pawn arrangements by pawns, edge pawns, promotion
    budget, and stacking captures.

    Promotion traffic cannot be converted to a sound one-color capture cost;
    it depends on both final armies.  This table therefore retains the
    promotion coordinate while leaving the capture coordinate equal to the
    independently necessary stacking cost.  The joint material sum applies
    the two-color promotion guard later.
    """

    table = [
        [[[0 for _ in range(16)] for _ in range(9)] for _ in range(9)]
        for _ in range(9)
    ]
    for pawns, edge_plane in enumerate(one_color_edge_aware_stacking_pawn_table()):
        for edge_pawns, row in enumerate(edge_plane):
            for promotions in range(9 - pawns):
                for stacking_captures, count in enumerate(row):
                    if count:
                        table[pawns][edge_pawns][promotions][
                            stacking_captures
                        ] += count
    return tuple(
        tuple(tuple(tuple(row) for row in plane) for plane in cube)
        for cube in table
    )


@cache
def one_color_non_pawn_polynomial_exact_promotions(
    pawns: int,
    promotions: int,
    *,
    fixed_rooks: int = 0,
) -> tuple[Fraction, ...]:
    r"""
    Return \(A_\rho(z)\) after validating `promotions` against `pawns`.

    The `pawns` argument limits how many visible promoted non-pawns can be
    supplied by missing original pawns of this color.  Fixed castling pieces
    are removed from the residual polynomial.
    """

    if not 0 <= pawns <= 8:
        raise ValueError("pawns must lie between 0 and 8")
    if not 0 <= promotions <= 8 - pawns:
        raise ValueError("promotions must lie between 0 and 8 - pawns")

    return one_color_non_pawn_polynomial_visible_promotions(
        promotions,
        fixed_rooks=fixed_rooks,
    )


@cache
def one_color_non_pawn_polynomial_visible_promotions(
    promotions: int,
    *,
    fixed_rooks: int = 0,
) -> tuple[Fraction, ...]:
    r"""
    Return \(A_\rho(z)\) for exactly `promotions` visible promoted non-pawns.

    Final multiplicities determine visible promotions.  After `fixed_rooks`
    original rooks are removed, residual rooks beyond `2 - fixed_rooks`
    require promotions.
    """

    if not 0 <= promotions <= 8:
        raise ValueError("promotions must lie between 0 and 8")
    fixed_castling_piece_count(fixed_rooks)

    coefficients = defaultdict(Fraction)
    for queens in range(2 + promotions):
        queen_promotions = max(queens - 1, 0)
        for rooks in range(
            3 - fixed_rooks + promotions - queen_promotions
        ):
            rook_promotions = max(rooks - (2 - fixed_rooks), 0)
            for bishops in range(3 + promotions - queen_promotions - rook_promotions):
                bishop_promotions = max(bishops - 2, 0)
                for knights in range(
                    3
                    + promotions
                    - queen_promotions
                    - rook_promotions
                    - bishop_promotions
                ):
                    knight_promotions = max(knights - 2, 0)
                    if (
                        queen_promotions
                        + rook_promotions
                        + bishop_promotions
                        + knight_promotions
                        != promotions
                    ):
                        continue
                    pieces = (
                        1
                        - int(fixed_rooks > 0)
                        + queens
                        + rooks
                        + bishops
                        + knights
                    )
                    coefficient = Fraction(
                        1,
                        _FACTORIALS[queens]
                        * _FACTORIALS[rooks]
                        * _FACTORIALS[bishops]
                        * _FACTORIALS[knights],
                    )
                    coefficients[pieces] += coefficient

    max_degree = max(coefficients, default=0)
    return tuple(coefficients[degree] for degree in range(max_degree + 1))


@cache
def one_color_non_pawn_polynomial(
    pawns: int,
    *,
    fixed_rooks: int = 0,
) -> tuple[Fraction, ...]:
    r"""
    Return \(A_w(z)\) for a side with `pawns` pawns still on the board.

    Unless fixed by castling rights, the polynomial requires the king.  It
    allows each unfixed original non-king non-pawn piece to be absent and up to
    `8 - pawns` visible promoted non-pawns.
    """

    return _sum_polynomials(
        tuple(
            one_color_non_pawn_polynomial_exact_promotions(
                pawns,
                promotions,
                fixed_rooks=fixed_rooks,
            )
            for promotions in range(9 - pawns)
        )
    )


@cache
def non_pawn_arrangement_count(
    white_pawns: int,
    black_pawns: int,
    *,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
    reserved_empty_squares: int = 0,
) -> int:
    """
    Count non-pawn arrangements after fixing pawn squares.

    # Parameters
    ------------
    - `white_pawns`: Number of white pawns occupying pawn squares.
    - `black_pawns`: Number of black pawns occupying pawn squares.
    - `white_fixed_rooks`: White castling rooks fixed on home squares.
    - `black_fixed_rooks`: Black castling rooks fixed on home squares.
    - `reserved_empty_squares`: Additional squares unavailable to non-pawns.

    # Returns
    ---------
    - `count`: Exact number of ways to place the remaining non-pawns on the
      still-open squares under the material bound used in `Counting.tex`.
    """

    fixed_pieces = fixed_castling_piece_count(
        white_fixed_rooks
    ) + fixed_castling_piece_count(black_fixed_rooks)
    if reserved_empty_squares < 0:
        raise ValueError("reserved_empty_squares must be nonnegative")
    open_squares = (
        64
        - white_pawns
        - black_pawns
        - fixed_pieces
        - reserved_empty_squares
    )
    coefficient_polynomial = _multiply_polynomials(
        one_color_non_pawn_polynomial(
            white_pawns,
            fixed_rooks=white_fixed_rooks,
        ),
        one_color_non_pawn_polynomial(
            black_pawns,
            fixed_rooks=black_fixed_rooks,
        ),
    )
    total = sum(
        Fraction(_falling_power(open_squares, pieces)) * coefficient
        for pieces, coefficient in enumerate(coefficient_polynomial)
    )
    if total.denominator != 1:
        raise ArithmeticError("Non-pawn arrangement count was not integral.")
    return total.numerator


@cache
def non_pawn_arrangement_count_with_capture_floor(
    white_pawns: int,
    black_pawns: int,
    minimum_captures: int,
    *,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
    reserved_empty_squares: int = 0,
) -> int:
    """Count pawn-budget material terms leaving the required men absent."""

    if minimum_captures < 0:
        raise ValueError("minimum_captures must be nonnegative")
    if reserved_empty_squares < 0:
        raise ValueError("reserved_empty_squares must be nonnegative")

    fixed_pieces = fixed_castling_piece_count(
        white_fixed_rooks
    ) + fixed_castling_piece_count(black_fixed_rooks)
    open_squares = (
        64
        - white_pawns
        - black_pawns
        - fixed_pieces
        - reserved_empty_squares
    )
    maximum_non_pawns = (
        32
        - white_pawns
        - black_pawns
        - fixed_pieces
        - minimum_captures
    )
    if open_squares < 0 or maximum_non_pawns < 0:
        return 0

    coefficient_polynomial = _multiply_polynomials(
        one_color_non_pawn_polynomial(
            white_pawns,
            fixed_rooks=white_fixed_rooks,
        ),
        one_color_non_pawn_polynomial(
            black_pawns,
            fixed_rooks=black_fixed_rooks,
        ),
    )
    total = sum(
        Fraction(_falling_power(open_squares, pieces)) * coefficient
        for pieces, coefficient in enumerate(coefficient_polynomial)
        if pieces <= maximum_non_pawns
    )
    if total.denominator != 1:
        raise ArithmeticError("Capture-floor arrangement count was not integral.")
    return total.numerator


@cache
def non_pawn_arrangement_count_with_capture_caps(
    white_pawns: int,
    white_promotions: int,
    black_pawns: int,
    black_promotions: int,
    white_capture_consumption: int,
    black_capture_consumption: int,
) -> int:
    """
    Count non-pawns after fixing pawns, promotions, and capture consumption.

    A side's own non-pawn count is capped by the opponent's pawn-history
    captures, because those captures consume that side's material.
    """

    white_cap = 16 - white_pawns - black_capture_consumption
    black_cap = 16 - black_pawns - white_capture_consumption
    if white_cap < 0 or black_cap < 0:
        return 0

    open_squares = 64 - white_pawns - black_pawns
    white_polynomial = one_color_non_pawn_polynomial_exact_promotions(
        white_pawns,
        white_promotions,
    )
    black_polynomial = one_color_non_pawn_polynomial_exact_promotions(
        black_pawns,
        black_promotions,
    )
    total = Fraction(0)
    for white_pieces, white_coefficient in enumerate(white_polynomial):
        if white_pieces > white_cap:
            continue
        for black_pieces, black_coefficient in enumerate(black_polynomial):
            if black_pieces > black_cap:
                continue
            total += (
                Fraction(_falling_power(open_squares, white_pieces + black_pieces))
                * white_coefficient
                * black_coefficient
            )
    if total.denominator != 1:
        raise ArithmeticError("Non-pawn arrangement count was not integral.")
    return total.numerator


@cache
def non_pawn_arrangement_count_with_joint_capture_budget(
    white_pawns: int,
    white_promotions: int,
    black_pawns: int,
    black_promotions: int,
    white_missing_files: int,
    black_missing_files: int,
    white_stack_captures: int,
    black_stack_captures: int,
    *,
    opposed_files: int | None = None,
    reserved_empty_squares: int = 0,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
) -> int:
    """
    Count non-pawns with side-specific stack caps and the promotion guard.

    Stacking and absent-stack captures are color-specific because white pawn
    captures consume black material and conversely.  Promotion feasibility is
    checked against the final material term.  When the opposed-file count is
    supplied, the term must also meet the resulting minimum number of opposed
    pawn files, and the overlapping total-capture floor is applied with a
    maximum.  Reserved empty squares are known not to contain pawns and are also
    withheld from non-pawn placement.  Castling pieces are removed from the
    residual piece, material-cap, and square counts.
    """

    if reserved_empty_squares < 0:
        raise ValueError("reserved_empty_squares must be nonnegative")

    white_captured_pawns = 8 - white_pawns - white_promotions
    black_captured_pawns = 8 - black_pawns - black_promotions
    if white_captured_pawns < 0 or black_captured_pawns < 0:
        return 0

    white_absence_captures = max(
        0,
        white_missing_files - white_captured_pawns - white_promotions,
    )
    black_absence_captures = max(
        0,
        black_missing_files - black_captured_pawns - black_promotions,
    )
    white_pawn_captures = max(white_stack_captures, white_absence_captures)
    black_pawn_captures = max(black_stack_captures, black_absence_captures)

    white_fixed_pieces = fixed_castling_piece_count(white_fixed_rooks)
    black_fixed_pieces = fixed_castling_piece_count(black_fixed_rooks)
    white_cap = (
        16 - white_pawns - black_pawn_captures - white_fixed_pieces
    )
    black_cap = (
        16 - black_pawns - white_pawn_captures - black_fixed_pieces
    )
    opposed_file_capture_floor = (
        minimum_captures_for_non_opposed_files(opposed_files)
        if opposed_files is not None
        else 0
    )
    total_capture_consumption = max(
        white_pawn_captures + black_pawn_captures,
        opposed_file_capture_floor,
    )
    fixed_pieces = white_fixed_pieces + black_fixed_pieces
    total_cap = (
        32
        - white_pawns
        - black_pawns
        - total_capture_consumption
        - fixed_pieces
    )
    if white_cap < 0 or black_cap < 0 or total_cap < 0:
        return 0

    open_squares = (
        64
        - white_pawns
        - black_pawns
        - reserved_empty_squares
        - fixed_pieces
    )
    if open_squares < 0:
        return 0
    white_polynomial = one_color_non_pawn_polynomial_visible_promotions(
        white_promotions,
        fixed_rooks=white_fixed_rooks,
    )
    black_polynomial = one_color_non_pawn_polynomial_visible_promotions(
        black_promotions,
        fixed_rooks=black_fixed_rooks,
    )
    total = Fraction(0)
    for white_pieces, white_coefficient in enumerate(white_polynomial):
        if white_pieces > white_cap:
            continue
        for black_pieces, black_coefficient in enumerate(black_polynomial):
            if black_pieces > black_cap:
                continue
            piece_count = white_pieces + black_pieces
            if piece_count > total_cap:
                continue
            required_opposed_files = minimum_required_opposed_files(
                white_pawns,
                white_promotions,
                black_pawns,
                black_promotions,
                white_pieces,
                black_pieces,
                white_fixed_rooks=white_fixed_rooks,
                black_fixed_rooks=black_fixed_rooks,
            )
            if required_opposed_files is None:
                continue
            if (
                opposed_files is not None
                and opposed_files < required_opposed_files
            ):
                continue
            total += (
                Fraction(_falling_power(open_squares, piece_count))
                * white_coefficient
                * black_coefficient
            )
    if total.denominator != 1:
        raise ArithmeticError("Non-pawn arrangement count was not integral.")
    return total.numerator


@cache
def non_pawn_arrangement_count_with_tromp_constraints(
    white_pawns: int,
    white_promotions: int,
    black_pawns: int,
    black_promotions: int,
    opposed_file_capacity: int,
    *,
    reserved_empty_squares: int = 0,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
) -> int:
    """Count one material branch using Tromp's guards but no pawn geometry."""

    if reserved_empty_squares < 0:
        raise ValueError("reserved_empty_squares must be nonnegative")
    if not 0 <= opposed_file_capacity <= 8:
        raise ValueError("opposed_file_capacity must lie between 0 and 8")
    if (
        white_promotions > 8 - white_pawns
        or black_promotions > 8 - black_pawns
    ):
        return 0

    white_fixed_pieces = fixed_castling_piece_count(white_fixed_rooks)
    black_fixed_pieces = fixed_castling_piece_count(black_fixed_rooks)
    fixed_pieces = white_fixed_pieces + black_fixed_pieces
    white_cap = 16 - white_pawns - white_fixed_pieces
    black_cap = 16 - black_pawns - black_fixed_pieces
    total_cap = 32 - white_pawns - black_pawns - fixed_pieces
    open_squares = (
        64
        - white_pawns
        - black_pawns
        - reserved_empty_squares
        - fixed_pieces
    )
    if min(white_cap, black_cap, total_cap, open_squares) < 0:
        return 0

    white_polynomial = one_color_non_pawn_polynomial_visible_promotions(
        white_promotions,
        fixed_rooks=white_fixed_rooks,
    )
    black_polynomial = one_color_non_pawn_polynomial_visible_promotions(
        black_promotions,
        fixed_rooks=black_fixed_rooks,
    )
    total = Fraction(0)
    for white_pieces, white_coefficient in enumerate(white_polynomial):
        if white_pieces > white_cap:
            continue
        for black_pieces, black_coefficient in enumerate(black_polynomial):
            if black_pieces > black_cap:
                continue
            piece_count = white_pieces + black_pieces
            if piece_count > total_cap:
                continue
            required_opposed_files = minimum_required_opposed_files(
                white_pawns,
                white_promotions,
                black_pawns,
                black_promotions,
                white_pieces,
                black_pieces,
                white_fixed_rooks=white_fixed_rooks,
                black_fixed_rooks=black_fixed_rooks,
            )
            if (
                required_opposed_files is None
                or opposed_file_capacity < required_opposed_files
            ):
                continue
            total += (
                Fraction(_falling_power(open_squares, piece_count))
                * white_coefficient
                * black_coefficient
            )
    if total.denominator != 1:
        raise ArithmeticError("Tromp-constraint arrangement count was not integral.")
    return total.numerator


def _same_constraint_bound_for_fixed_rooks(
    pawn_table: tuple[OpposedFilePawnClass, ...],
    reserved_empty_squares: int,
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Count one castling branch of the direct Tromp-image quotient."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)
    return sum(
        pawn_class.count
        * non_pawn_arrangement_count_with_tromp_constraints(
            pawn_class.white_pawns,
            white_promotions,
            pawn_class.black_pawns,
            black_promotions,
            pawn_class.opposed_files,
            reserved_empty_squares=reserved_empty_squares,
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
        )
        for pawn_class in pawn_table
        for white_promotions in range(9 - pawn_class.white_pawns)
        for black_promotions in range(9 - pawn_class.black_pawns)
    )


@cache
def no_promotion_diagram_bound() -> int:
    """Count the original-inventory specialization, not no-promotion histories."""

    return sum(
        pawn_class.count
        * non_pawn_arrangement_count_with_tromp_constraints(
            pawn_class.white_pawns,
            0,
            pawn_class.black_pawns,
            0,
            pawn_class.opposed_files,
        )
        for pawn_class in two_color_opposed_file_pawn_table()
    )


@cache
def same_constraint_direct_bound() -> DiagramBoundResult:
    """Count the image of Tromp's witness construction exactly once."""

    ordinary_table = two_color_opposed_file_pawn_table()
    en_passant_table = tromp_image_en_passant_pawn_table()
    diagram_bound = _same_constraint_bound_for_fixed_rooks(
        ordinary_table,
        0,
        0,
        0,
    )
    en_passant_bound = _same_constraint_bound_for_fixed_rooks(
        en_passant_table,
        2,
        0,
        0,
    )
    castling_diagram_bound = sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * _same_constraint_bound_for_fixed_rooks(
            ordinary_table,
            0,
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )
    castling_en_passant_bound = sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * _same_constraint_bound_for_fixed_rooks(
            en_passant_table,
            2,
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=2
        * (castling_diagram_bound + castling_en_passant_bound),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


@cache
def coverage_safe_direct_bound() -> DiagramBoundResult:
    """Count a directly proved superset of reachable ordinary positions."""

    ordinary_table = two_color_opposed_file_pawn_table()
    en_passant_table = two_color_opposed_file_en_passant_pawn_table()
    diagram_bound = _same_constraint_bound_for_fixed_rooks(
        ordinary_table,
        0,
        0,
        0,
    )
    en_passant_bound = _same_constraint_bound_for_fixed_rooks(
        en_passant_table,
        2,
        0,
        0,
    )
    castling_diagram_bound = sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * _same_constraint_bound_for_fixed_rooks(
            ordinary_table,
            0,
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )
    castling_en_passant_bound = sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * _same_constraint_bound_for_fixed_rooks(
            en_passant_table,
            2,
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=2
        * (castling_diagram_bound + castling_en_passant_bound),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


@cache
def promotion_aware_strip_diagram_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """
    Return the strip bound after fixing castling pieces on their home squares.
    """

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)

    table = two_color_stacking_pawn_table()
    total = 0
    for pawn_class in table:
        for white_promotions in range(9 - pawn_class.white_pawns):
            for black_promotions in range(9 - pawn_class.black_pawns):
                total += (
                    pawn_class.count
                    * non_pawn_arrangement_count_with_joint_capture_budget(
                        pawn_class.white_pawns,
                        white_promotions,
                        pawn_class.black_pawns,
                        black_promotions,
                        pawn_class.white_missing_files,
                        pawn_class.black_missing_files,
                        pawn_class.white_stack_captures,
                        pawn_class.black_stack_captures,
                        opposed_files=pawn_class.opposed_files,
                        reserved_empty_squares=0,
                        white_fixed_rooks=white_fixed_rooks,
                        black_fixed_rooks=black_fixed_rooks,
                    )
                )
    return total


@cache
def promotion_aware_strip_diagram_bound() -> int:
    """Return the unannotated promotion-aware strip diagram bound."""

    return promotion_aware_strip_diagram_bound_for_fixed_rooks(0, 0)


@cache
def castling_annotated_promotion_aware_strip_diagram_bound() -> int:
    """Return the strip diagram/right-mask bound before choosing a turn."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * promotion_aware_strip_diagram_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


@cache
def promotion_aware_strip_en_passant_state_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Return the canonical en-passant strip bound for fixed castling pieces."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)

    total = 0
    for pawn_class in two_color_strip_en_passant_pawn_table():
        for white_promotions in range(9 - pawn_class.white_pawns):
            for black_promotions in range(9 - pawn_class.black_pawns):
                total += (
                    pawn_class.count
                    * non_pawn_arrangement_count_with_joint_capture_budget(
                        pawn_class.white_pawns,
                        white_promotions,
                        pawn_class.black_pawns,
                        black_promotions,
                        pawn_class.white_missing_files,
                        pawn_class.black_missing_files,
                        pawn_class.white_stack_captures,
                        pawn_class.black_stack_captures,
                        opposed_files=pawn_class.opposed_files,
                        reserved_empty_squares=2,
                        white_fixed_rooks=white_fixed_rooks,
                        black_fixed_rooks=black_fixed_rooks,
                    )
                )
    return total


@cache
def promotion_aware_strip_en_passant_state_bound() -> int:
    """Return the canonical promotion-aware en-passant strip bound."""

    return promotion_aware_strip_en_passant_state_bound_for_fixed_rooks(0, 0)


@cache
def castling_annotated_promotion_aware_strip_en_passant_state_bound() -> int:
    """Return the canonical en-passant strip state/right-mask bound."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * promotion_aware_strip_en_passant_state_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


def promotion_aware_mixed_strip_cone_bound() -> DiagramBoundResult:
    """Return the historical strip-diagram/cone-en-passant mixed bound."""

    diagram_bound = promotion_aware_strip_diagram_bound()
    en_passant_bound = promotion_aware_en_passant_state_bound()
    castling_diagram_bound = (
        castling_annotated_promotion_aware_strip_diagram_bound()
    )
    castling_en_passant_bound = castling_annotated_en_passant_state_bound()
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=castling_aware_position_bound(
            castling_diagram_bound,
            castling_en_passant_bound,
        ),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


def promotion_aware_strip_bound() -> DiagramBoundResult:
    """Return the wholly strip-based diagram and enriched-state bounds."""

    diagram_bound = promotion_aware_strip_diagram_bound()
    en_passant_bound = promotion_aware_strip_en_passant_state_bound()
    castling_diagram_bound = (
        castling_annotated_promotion_aware_strip_diagram_bound()
    )
    castling_en_passant_bound = (
        castling_annotated_promotion_aware_strip_en_passant_state_bound()
    )
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=castling_aware_position_bound(
            castling_diagram_bound,
            castling_en_passant_bound,
        ),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


@cache
def cylindrical_cone_valid_joint_pawn_bound(
    white_pawns: int,
    black_pawns: int,
) -> int:
    """Bound disjoint two-color placements from one-color cone-valid counts."""

    coefficients = CYLINDRICAL_CONE_VALID_ONE_COLOR_PAWN_COUNTS
    if not 0 <= white_pawns < len(coefficients):
        raise ValueError("white_pawns must lie between 0 and 8")
    if not 0 <= black_pawns < len(coefficients):
        raise ValueError("black_pawns must lie between 0 and 8")

    white_count = coefficients[white_pawns]
    black_count = coefficients[black_pawns]
    return min(
        white_count * black_count,
        white_count * math.comb(48 - white_pawns, black_pawns),
        black_count * math.comb(48 - black_pawns, white_pawns),
    )


@cache
def black_to_move_en_passant_pawn_state_count(
    white_pawns: int,
    black_pawns: int,
) -> int:
    """Count target-annotated strip pawn states after a white double step.

    The target file is part of the state.  The white pawn is on rank four, its
    origin and passed-over squares are empty, and at least one adjacent black
    pawn is present to capture it under Tromp's position convention.  Two
    eligible capturers still define one target state.
    """

    if not 0 <= white_pawns <= 8:
        raise ValueError("white_pawns must lie between 0 and 8")
    if not 0 <= black_pawns <= 8:
        raise ValueError("black_pawns must lie between 0 and 8")
    if white_pawns == 0 or black_pawns == 0:
        return 0

    edge_file_black_choices = math.comb(45, black_pawns) - math.comb(
        44,
        black_pawns,
    )
    interior_file_black_choices = math.comb(45, black_pawns) - math.comb(
        43,
        black_pawns,
    )
    remaining_white_choices = math.comb(45 - black_pawns, white_pawns - 1)
    return remaining_white_choices * (
        2 * edge_file_black_choices + 6 * interior_file_black_choices
    )


@cache
def pawn_count_promotion_budget_diagram_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Bound diagrams using only pawn counts to limit visible promotions."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)
    return sum(
        choose2(48, white_pawns, black_pawns)
        * non_pawn_arrangement_count(
            white_pawns,
            black_pawns,
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
        )
        for white_pawns in range(9)
        for black_pawns in range(9)
    )


@cache
def pawn_count_promotion_budget_en_passant_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Bound canonical en-passant states using only pawn-count budgets."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)
    return sum(
        black_to_move_en_passant_pawn_state_count(white_pawns, black_pawns)
        * non_pawn_arrangement_count(
            white_pawns,
            black_pawns,
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
            reserved_empty_squares=2,
        )
        for white_pawns in range(9)
        for black_pawns in range(9)
    )


@cache
def castling_annotated_pawn_count_promotion_budget_diagram_bound() -> int:
    """Count compatible castling masks in the pawn-count diagram branch."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * pawn_count_promotion_budget_diagram_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


@cache
def castling_annotated_pawn_count_promotion_budget_en_passant_bound() -> int:
    """Count compatible castling masks in the pawn-count en-passant branch."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * pawn_count_promotion_budget_en_passant_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


@cache
def pawn_count_promotion_budget_bound() -> DiagramBoundResult:
    """Return the diagram and enriched-state pawn-count budget bounds."""

    diagram_bound = pawn_count_promotion_budget_diagram_bound_for_fixed_rooks(0, 0)
    en_passant_bound = pawn_count_promotion_budget_en_passant_bound_for_fixed_rooks(
        0,
        0,
    )
    castling_diagram_bound = (
        castling_annotated_pawn_count_promotion_budget_diagram_bound()
    )
    castling_en_passant_bound = (
        castling_annotated_pawn_count_promotion_budget_en_passant_bound()
    )
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=2
        * (castling_diagram_bound + castling_en_passant_bound),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


def _non_opposed_file_capture_bound_for_fixed_rooks(
    pawn_table: tuple[OpposedFilePawnClass, ...],
    white_fixed_rooks: int,
    black_fixed_rooks: int,
    *,
    reserved_empty_squares: int,
) -> int:
    """Apply the non-opposed-file capture floor to one pawn table."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)
    return sum(
        pawn_class.count
        * non_pawn_arrangement_count_with_capture_floor(
            pawn_class.white_pawns,
            pawn_class.black_pawns,
            minimum_captures_for_non_opposed_files(
                pawn_class.opposed_files,
            ),
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
            reserved_empty_squares=reserved_empty_squares,
        )
        for pawn_class in pawn_table
    )


@cache
def non_opposed_file_capture_diagram_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Bound diagrams by pawn counts and the non-opposed-file capture floor."""

    return _non_opposed_file_capture_bound_for_fixed_rooks(
        two_color_opposed_file_pawn_table(),
        white_fixed_rooks,
        black_fixed_rooks,
        reserved_empty_squares=0,
    )


@cache
def non_opposed_file_capture_en_passant_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Bound canonical EP states after fixing the target before file classes."""

    return _non_opposed_file_capture_bound_for_fixed_rooks(
        two_color_opposed_file_en_passant_pawn_table(),
        white_fixed_rooks,
        black_fixed_rooks,
        reserved_empty_squares=2,
    )


@cache
def castling_annotated_non_opposed_file_capture_diagram_bound() -> int:
    """Count compatible castling masks in the non-opposed-file branch."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * non_opposed_file_capture_diagram_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


@cache
def castling_annotated_non_opposed_file_capture_en_passant_bound() -> int:
    """Count compatible castling masks in the target-first EP branch."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * non_opposed_file_capture_en_passant_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


@cache
def non_opposed_file_capture_bound() -> DiagramBoundResult:
    """Return the diagram and enriched-state non-opposed-file bounds."""

    diagram_bound = non_opposed_file_capture_diagram_bound_for_fixed_rooks(0, 0)
    en_passant_bound = non_opposed_file_capture_en_passant_bound_for_fixed_rooks(
        0,
        0,
    )
    castling_diagram_bound = (
        castling_annotated_non_opposed_file_capture_diagram_bound()
    )
    castling_en_passant_bound = (
        castling_annotated_non_opposed_file_capture_en_passant_bound()
    )
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=2
        * (castling_diagram_bound + castling_en_passant_bound),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


@cache
def cylindrical_cone_valid_en_passant_pawn_bound(
    white_pawns: int,
    black_pawns: int,
) -> int:
    """Bound canonical en-passant pawn states using strip and cone bounds."""

    raw_state_count = black_to_move_en_passant_pawn_state_count(
        white_pawns,
        black_pawns,
    )
    target_files_per_placement = min(white_pawns, 2 * black_pawns, 8)
    cone_state_bound = target_files_per_placement * (
        cylindrical_cone_valid_joint_pawn_bound(white_pawns, black_pawns)
    )
    return min(raw_state_count, cone_state_bound)


@cache
def promotion_aware_en_passant_state_bound_for_pawn_counts(
    white_pawns: int,
    black_pawns: int,
    *,
    white_fixed_rooks: int = 0,
    black_fixed_rooks: int = 0,
) -> int:
    """Bound canonical black-to-move en-passant states at fixed pawn counts."""

    pawn_bound = cylindrical_cone_valid_en_passant_pawn_bound(
        white_pawns,
        black_pawns,
    )
    total = 0
    for white_promotions in range(9 - white_pawns):
        for black_promotions in range(9 - black_pawns):
            total += (
                pawn_bound
                * non_pawn_arrangement_count_with_joint_capture_budget(
                    white_pawns=white_pawns,
                    white_promotions=white_promotions,
                    black_pawns=black_pawns,
                    black_promotions=black_promotions,
                    white_missing_files=0,
                    black_missing_files=0,
                    white_stack_captures=0,
                    black_stack_captures=0,
                    reserved_empty_squares=2,
                    white_fixed_rooks=white_fixed_rooks,
                    black_fixed_rooks=black_fixed_rooks,
                )
            )
    return total


@cache
def promotion_aware_en_passant_state_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """Bound canonical en-passant states after fixing castling pieces."""

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)

    return sum(
        promotion_aware_en_passant_state_bound_for_pawn_counts(
            white_pawns,
            black_pawns,
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
        )
        for white_pawns in range(9)
        for black_pawns in range(9)
    )


@cache
def promotion_aware_en_passant_state_bound() -> int:
    """Bound unannotated en-passant states with black to move."""

    return promotion_aware_en_passant_state_bound_for_fixed_rooks(0, 0)


@cache
def castling_annotated_en_passant_state_bound() -> int:
    """Bound canonical en-passant state/castling-right pairs."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * promotion_aware_en_passant_state_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


def en_passant_aware_position_bound(
    diagram_bound: int,
    canonical_en_passant_state_bound: int,
) -> int:
    """Lift raw bounds with a blanket castling-mask factor.

    There are two no-en-passant side-to-move branches and two color-reversed
    en-passant branches.  Each branch has at most sixteen castling-rights states.
    """

    if diagram_bound < 0 or canonical_en_passant_state_bound < 0:
        raise ValueError("state bounds must be nonnegative")
    return 32 * (diagram_bound + canonical_en_passant_state_bound)


def castling_aware_position_bound(
    castling_annotated_diagram_bound: int,
    castling_annotated_canonical_en_passant_bound: int,
) -> int:
    """Lift castling-annotated no-en-passant and canonical en-passant bounds."""

    if (
        castling_annotated_diagram_bound < 0
        or castling_annotated_canonical_en_passant_bound < 0
    ):
        raise ValueError("state bounds must be nonnegative")
    return 2 * (
        castling_annotated_diagram_bound
        + castling_annotated_canonical_en_passant_bound
    )


@cache
def cylindrical_cone_valid_diagram_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    r"""
    Return the cone-valid diagram bound with castling pieces fixed.

    For each pawn-count pair, the joint coefficient is bounded three ways:
    independently selecting the colors, fixing white and choosing black from
    the remaining squares, and the color-reversed version.  Their minimum is
    still an upper bound and partially restores opposite-color square
    exclusivity.  Exact visible-promotion branches then impose the global
    promotion capture-consumption cap before placing non-pawns.
    """

    fixed_castling_piece_count(white_fixed_rooks)
    fixed_castling_piece_count(black_fixed_rooks)
    total = 0
    for white_pawns in range(9):
        for black_pawns in range(9):
            pawn_bound = cylindrical_cone_valid_joint_pawn_bound(
                white_pawns,
                black_pawns,
            )
            for white_promotions in range(9 - white_pawns):
                for black_promotions in range(9 - black_pawns):
                    total += (
                        pawn_bound
                        * non_pawn_arrangement_count_with_joint_capture_budget(
                            white_pawns=white_pawns,
                            white_promotions=white_promotions,
                            black_pawns=black_pawns,
                            black_promotions=black_promotions,
                            white_missing_files=0,
                            black_missing_files=0,
                            white_stack_captures=0,
                            black_stack_captures=0,
                            reserved_empty_squares=0,
                            white_fixed_rooks=white_fixed_rooks,
                            black_fixed_rooks=black_fixed_rooks,
                        )
                    )
    return total


@cache
def cylindrical_cone_valid_diagram_bound() -> int:
    """Return the unannotated promotion-aware cone-valid diagram bound."""

    return cylindrical_cone_valid_diagram_bound_for_fixed_rooks(0, 0)


@cache
def castling_annotated_cylindrical_cone_valid_diagram_bound() -> int:
    """Return the cone-valid diagram/right-mask bound before choosing a turn."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * cylindrical_cone_valid_diagram_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


def cylindrical_cone_valid_bound() -> DiagramBoundResult:
    """Return promotion-aware cone-valid diagram and enriched-state bounds."""

    diagram_bound = cylindrical_cone_valid_diagram_bound()
    en_passant_bound = promotion_aware_en_passant_state_bound()
    castling_diagram_bound = (
        castling_annotated_cylindrical_cone_valid_diagram_bound()
    )
    castling_en_passant_bound = castling_annotated_en_passant_state_bound()
    return DiagramBoundResult(
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=castling_aware_position_bound(
            castling_diagram_bound,
            castling_en_passant_bound,
        ),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


@cache
def cone_conditioned_diagram_bound_for_fixed_rooks(
    white_fixed_rooks: int,
    black_fixed_rooks: int,
) -> int:
    """
    Return the file-distinguished cone bound with castling pieces fixed.

    The result is an upper bound because it applies only cone legality,
    material availability, required kings, square exclusivity, and a
    file-distinguished pawn-arrangement overcount.
    """

    return sum(
        coefficient
        * non_pawn_arrangement_count(
            white_pawns,
            black_pawns,
            white_fixed_rooks=white_fixed_rooks,
            black_fixed_rooks=black_fixed_rooks,
        )
        for white_pawns, row in enumerate(cone_pawn_coefficients())
        for black_pawns, coefficient in enumerate(row)
    )


@cache
def cone_conditioned_diagram_bound() -> int:
    """Return the unannotated file-distinguished cone diagram bound."""

    return cone_conditioned_diagram_bound_for_fixed_rooks(0, 0)


@cache
def castling_annotated_cone_conditioned_diagram_bound() -> int:
    """Return the file-distinguished cone diagram/right-mask bound."""

    return sum(
        fixed_rook_multiplier(white_fixed_rooks)
        * fixed_rook_multiplier(black_fixed_rooks)
        * cone_conditioned_diagram_bound_for_fixed_rooks(
            white_fixed_rooks,
            black_fixed_rooks,
        )
        for white_fixed_rooks in range(3)
        for black_fixed_rooks in range(3)
    )


def cone_conditioned_bound() -> ConeBoundResult:
    """
    Return the cone-conditioned bound and Tromp diagnostic count.

    # Returns
    ---------
    - `result`: Bound for diagrams, its en-passant-aware enriched bound, and
      Tromp's reported count for diagnostic comparison.
    """

    diagram_bound = cone_conditioned_diagram_bound()
    en_passant_bound = promotion_aware_en_passant_state_bound()
    castling_diagram_bound = castling_annotated_cone_conditioned_diagram_bound()
    castling_en_passant_bound = castling_annotated_en_passant_state_bound()
    return ConeBoundResult(
        pawn_coefficients=cone_pawn_coefficients(),
        diagram_bound=diagram_bound,
        canonical_en_passant_state_bound=en_passant_bound,
        castling_annotated_diagram_bound=castling_diagram_bound,
        castling_annotated_canonical_en_passant_state_bound=(
            castling_en_passant_bound
        ),
        enriched_position_bound=castling_aware_position_bound(
            castling_diagram_bound,
            castling_en_passant_bound,
        ),
        tromp_reported_position_count=TROMP_REPORTED_POSITION_COUNT,
    )


def _format_scientific(value: int, *, precision: int = 4) -> str:
    """Format a positive integer in compact scientific notation."""

    if value == 0:
        return "0"
    exponent = len(str(abs(value))) - 1
    getcontext().prec = precision + 4
    mantissa = Decimal(value) / (Decimal(10) ** exponent)
    return f"{mantissa:.{precision - 1}f}e{exponent}"


def format_cone_bound_comparison(result: ConeBoundResult) -> str:
    """
    Format the cone-conditioned bound against published and diagnostic counts.

    # Parameters
    ------------
    - `result`: Result returned by `cone_conditioned_bound`.

    # Returns
    ---------
    - `text`: Display text for terminal output.
    """

    getcontext().prec = 16
    published_diagram_ratio = Decimal(result.diagram_bound) / (
        PUBLISHED_CHINCHALKAR_POSITION_BOUND
    )
    published_enriched_ratio = Decimal(result.enriched_position_bound) / (
        PUBLISHED_CHINCHALKAR_POSITION_BOUND
    )
    tromp_diagnostic_ratio = Decimal(result.enriched_position_bound) / Decimal(
        result.tromp_reported_position_count,
    )
    lines = [
        f"cone-conditioned diagram bound: {result.diagram_bound}",
        (
            "cone-conditioned diagram bound scientific: "
            f"{_format_scientific(result.diagram_bound)}"
        ),
        (
            "canonical en-passant state bound: "
            f"{result.canonical_en_passant_state_bound}"
        ),
        (
            "canonical en-passant state bound scientific: "
            f"{_format_scientific(result.canonical_en_passant_state_bound)}"
        ),
        f"cone-conditioned enriched bound: {result.enriched_position_bound}",
        (
            "cone-conditioned enriched bound scientific: "
            f"{_format_scientific(result.enriched_position_bound)}"
        ),
        (
            "Chinchalkar published upper bound (approximately): "
            f"{PUBLISHED_CHINCHALKAR_POSITION_BOUND}"
        ),
        (
            "diagram_bound / Chinchalkar_bound: "
            f"{published_diagram_ratio:.6E}"
        ),
        (
            "enriched_bound / Chinchalkar_bound: "
            f"{published_enriched_ratio:.6E}"
        ),
        (
            "Tromp reported count (diagnostic, not coverage-safe): "
            f"{result.tromp_reported_position_count}"
        ),
        (
            "enriched_bound / Tromp_reported_count (diagnostic): "
            f"{tromp_diagnostic_ratio:.6E}"
        ),
    ]
    return "\n".join(lines)


def _raw_armies(fixed_rooks: int, fixed_pawns: int) -> list[Army]:
    unfixed_rooks = 2 - fixed_rooks
    kings = unfixed_rooks // 2
    promotable_pawns = 8 - fixed_pawns
    armies = []
    for queens in range(2 + promotable_pawns):
        remaining_after_queens = promotable_pawns - max(queens - 1, 0)
        for rooks in range(unfixed_rooks + remaining_after_queens + 1):
            remaining_after_rooks = remaining_after_queens - max(
                rooks - unfixed_rooks,
                0,
            )
            for bishops in range(3 + remaining_after_rooks):
                remaining_after_bishops = remaining_after_rooks - max(bishops - 2, 0)
                for knights in range(3 + remaining_after_bishops):
                    remaining_after_knights = remaining_after_bishops - max(
                        knights - 2,
                        0,
                    )
                    promotions = promotable_pawns - remaining_after_knights
                    factorial_product = (
                        _FACTORIALS[kings]
                        * _FACTORIALS[queens]
                        * _FACTORIALS[rooks]
                        * _FACTORIALS[bishops]
                        * _FACTORIALS[knights]
                    )
                    for pawns in range(remaining_after_knights + 1):
                        armies.append(
                            Army(
                                pieces=kings + queens + rooks + bishops + knights,
                                pawns=pawns,
                                promotions=promotions,
                                factorial_product=factorial_product,
                            )
                        )
    return armies


@cache
def armies(fixed_rooks: int, fixed_pawns: int) -> tuple[tuple[Army, int], ...]:
    """
    Return unique armies and multiplicities for fixed rook/pawn constraints.

    # Parameters
    ------------
    - `fixed_rooks`: Rooks fixed by castling state.
    - `fixed_pawns`: Pawns fixed by en-passant state.

    # Returns
    ---------
    - `armies`: Unique army records paired with multiplicity.
    """

    return tuple(sorted(Counter(_raw_armies(fixed_rooks, fixed_pawns)).items()))


@cache
def grouped_armies(fixed_rooks: int, fixed_pawns: int) -> ArmyGroup:
    """
    Group armies by the fields used after army construction.

    # Parameters
    ------------
    - `fixed_rooks`: Rooks fixed by castling state.
    - `fixed_pawns`: Pawns fixed by en-passant state.

    # Returns
    ---------
    - `group`: Grouped armies with exact coefficients scaled by one denominator.
    """

    grouped_coefficients: defaultdict[tuple[int, int, int], Fraction] = defaultdict(
        Fraction,
    )
    for army, multiplicity in armies(fixed_rooks, fixed_pawns):
        grouped_coefficients[(army.pieces, army.pawns, army.promotions)] += Fraction(
            multiplicity,
            army.factorial_product,
        )
    denominator = 1
    for coefficient in grouped_coefficients.values():
        denominator = math.lcm(denominator, coefficient.denominator)
    grouped = []
    for (pieces, pawns_, promotions), coefficient in sorted(
        grouped_coefficients.items(),
    ):
        scaled = coefficient * denominator
        if scaled.denominator != 1:
            raise ArithmeticError("Grouped army coefficient did not scale exactly.")
        grouped.append(
            GroupedArmy(
                pieces=pieces,
                pawns=pawns_,
                promotions=promotions,
                scaled_coefficient=scaled.numerator,
            )
        )
    return ArmyGroup(tuple(grouped), denominator)


@cache
def pawns(fixed_pawns: int, white_pawns: int, black_pawns: int, opposed_files: int) -> int:
    """
    Count pawn distributions for one army-pair state.

    # Parameters
    ------------
    - `fixed_pawns`: One when en-passant fixes central pawn squares, else zero.
    - `white_pawns`: Unfixed white pawns.
    - `black_pawns`: Unfixed black pawns.
    - `opposed_files`: Minimum files with opposing pawns.

    # Returns
    ---------
    - `count`: Number of pawn distributions counted by Tromp's overcount.
    """

    if fixed_pawns == 0:
        return sum(
            mopps(opposed_files, sandwiched_space, 8)
            * choose2(
                48 - (2 * opposed_files) - sandwiched_space,
                white_pawns - opposed_files,
                black_pawns - opposed_files,
            )
            for sandwiched_space in range((4 * opposed_files) + 1)
        )

    def pawnsep(white_in_ep_file: int, black_in_ep_file: int, sandwiched: int) -> int:
        remaining_opposed_files = opposed_files - white_in_ep_file - black_in_ep_file
        return sum(
            mopps(remaining_opposed_files, sandwiched_space, 6)
            * choose2(
                44
                - opposed_files
                - remaining_opposed_files
                - sandwiched
                - sandwiched_space,
                white_pawns + black_in_ep_file - opposed_files,
                black_pawns + white_in_ep_file - opposed_files,
            )
            for sandwiched_space in range((4 * remaining_opposed_files) + 1)
        )

    total = pawnsep(0, 0, 0)
    if opposed_files > 1:
        total += sum(
            pawnsep(1, 1, white_sandwiched + black_sandwiched)
            for white_sandwiched in range(3)
            for black_sandwiched in range(2)
        )
    if opposed_files > 0:
        total += sum(pawnsep(1, 0, white_sandwiched) for white_sandwiched in range(3))
        total += sum(pawnsep(0, 1, black_sandwiched) for black_sandwiched in range(2))
    return total


def pawn_distribution_summation_terms(fixed_pawns: int, opposed_files: int) -> int:
    """
    Count top-level summation terms visited by `pawns`.

    # Parameters
    ------------
    - `fixed_pawns`: One when en-passant fixes central pawn squares, else zero.
    - `opposed_files`: Minimum files with opposing pawns.

    # Returns
    ---------
    - `terms`: Number of branch-level summation terms for this pawn case.
    """

    if fixed_pawns == 0:
        return (4 * opposed_files) + 1
    return 1 + (6 if opposed_files > 1 else 0) + (5 if opposed_files > 0 else 0)


def fixed_rook_multiplier(fixed_rooks: int) -> int:
    """Return Tromp's castling multiplier for a fixed-rook count."""

    fixed_castling_piece_count(fixed_rooks)
    return 2 if fixed_rooks == 1 else 1


def en_passant_multiplier(en_passant: int) -> int:
    """Return Tromp's en-passant multiplier."""

    return 14 if en_passant else 1


def count_case_without_multipliers_direct(
    fixed_white_rooks: int,
    fixed_black_rooks: int,
    fixed_pawns: int,
) -> tuple[int, IterationCounts]:
    """
    Count one fixed-rook/fixed-pawn case before final case multipliers.

    # Parameters
    ------------
    - `fixed_white_rooks`: White rooks fixed by castling state.
    - `fixed_black_rooks`: Black rooks fixed by castling state.
    - `fixed_pawns`: Pawns fixed by en-passant state.

    # Returns
    ---------
    - `result`: Count for this case before castling/en-passant multipliers.
    - `iteration_counts`: Conceptual loop counts for this case.
    """

    fixed_white_king = 1 if fixed_white_rooks else 0
    fixed_black_king = 1 if fixed_black_rooks else 0
    unfixed_pawns = 8 - fixed_pawns
    total = 0
    army_pair_cases = 0
    guard_passing_cases = 0
    pawn_terms = 0
    white_armies = armies(fixed_white_rooks, fixed_pawns)
    black_armies = armies(fixed_black_rooks, fixed_pawns)
    for white_army, white_multiplicity in white_armies:
        white_pawns_captured = (
            unfixed_pawns - white_army.pawns - white_army.promotions
        )
        for black_army, black_multiplicity in black_armies:
            army_pair_cases += 1
            black_pawns_captured = (
                unfixed_pawns - black_army.pawns - black_army.promotions
            )
            captures = (
                32
                - (2 * fixed_pawns)
                - fixed_white_king
                - fixed_black_king
                - fixed_white_rooks
                - fixed_black_rooks
                - white_army.pawns
                - black_army.pawns
                - white_army.pieces
                - black_army.pieces
            )
            max_unopposed_white_pawns = (
                black_pawns_captured + captures - white_army.promotions
            )
            if max_unopposed_white_pawns < 0:
                continue
            max_unopposed_black_pawns = (
                white_pawns_captured + captures - black_army.promotions
            )
            if max_unopposed_black_pawns < 0:
                continue
            guard_passing_cases += 1
            minimum_opposed_files = max(
                0,
                fixed_pawns + white_army.pawns - max_unopposed_white_pawns,
            )
            pawn_terms += pawn_distribution_summation_terms(
                fixed_pawns,
                minimum_opposed_files,
            )
            space = (
                64
                - (4 * fixed_pawns)
                - fixed_white_king
                - fixed_black_king
                - fixed_white_rooks
                - fixed_black_rooks
                - white_army.pawns
                - black_army.pawns
            )
            total += (
                white_multiplicity
                * black_multiplicity
                * pawns(
                    fixed_pawns,
                    white_army.pawns,
                    black_army.pawns,
                    minimum_opposed_files,
                )
                * _FALLING_POWERS[space][white_army.pieces + black_army.pieces]
                // (white_army.factorial_product * black_army.factorial_product)
            )
    return total, IterationCounts(
        army_pair_cases=army_pair_cases,
        guard_passing_army_pair_cases=guard_passing_cases,
        pawn_distribution_summation_terms=pawn_terms,
    )


@cache
def count_case_without_multipliers_grouped(
    fixed_white_rooks: int,
    fixed_black_rooks: int,
    fixed_pawns: int,
) -> tuple[int, IterationCounts]:
    """
    Count one fixed-rook/fixed-pawn case using grouped army coefficients.

    # Parameters
    ------------
    - `fixed_white_rooks`: White rooks fixed by castling state.
    - `fixed_black_rooks`: Black rooks fixed by castling state.
    - `fixed_pawns`: Pawns fixed by en-passant state.

    # Returns
    ---------
    - `result`: Count for this case before castling/en-passant multipliers.
    - `grouped_iteration_counts`: Actual grouped loop counts for this case.
    """

    fixed_white_king = 1 if fixed_white_rooks else 0
    fixed_black_king = 1 if fixed_black_rooks else 0
    unfixed_pawns = 8 - fixed_pawns
    total_scaled = 0
    army_pair_cases = 0
    guard_passing_cases = 0
    pawn_terms = 0
    white_group = grouped_armies(fixed_white_rooks, fixed_pawns)
    black_group = grouped_armies(fixed_black_rooks, fixed_pawns)
    for white_army in white_group.armies:
        white_pawns_captured = (
            unfixed_pawns - white_army.pawns - white_army.promotions
        )
        for black_army in black_group.armies:
            army_pair_cases += 1
            black_pawns_captured = (
                unfixed_pawns - black_army.pawns - black_army.promotions
            )
            captures = (
                32
                - (2 * fixed_pawns)
                - fixed_white_king
                - fixed_black_king
                - fixed_white_rooks
                - fixed_black_rooks
                - white_army.pawns
                - black_army.pawns
                - white_army.pieces
                - black_army.pieces
            )
            max_unopposed_white_pawns = (
                black_pawns_captured + captures - white_army.promotions
            )
            if max_unopposed_white_pawns < 0:
                continue
            max_unopposed_black_pawns = (
                white_pawns_captured + captures - black_army.promotions
            )
            if max_unopposed_black_pawns < 0:
                continue
            guard_passing_cases += 1
            minimum_opposed_files = max(
                0,
                fixed_pawns + white_army.pawns - max_unopposed_white_pawns,
            )
            pawn_terms += pawn_distribution_summation_terms(
                fixed_pawns,
                minimum_opposed_files,
            )
            space = (
                64
                - (4 * fixed_pawns)
                - fixed_white_king
                - fixed_black_king
                - fixed_white_rooks
                - fixed_black_rooks
                - white_army.pawns
                - black_army.pawns
            )
            total_scaled += (
                white_army.scaled_coefficient
                * black_army.scaled_coefficient
                * pawns(
                    fixed_pawns,
                    white_army.pawns,
                    black_army.pawns,
                    minimum_opposed_files,
                )
                * _FALLING_POWERS[space][white_army.pieces + black_army.pieces]
            )
    denominator = white_group.denominator * black_group.denominator
    quotient, remainder = divmod(total_scaled, denominator)
    if remainder:
        raise ArithmeticError("Grouped count did not divide by its denominator.")
    return quotient, IterationCounts(
        army_pair_cases=army_pair_cases,
        guard_passing_army_pair_cases=guard_passing_cases,
        pawn_distribution_summation_terms=pawn_terms,
    )


@cache
def count_positions_direct() -> CountResult:
    """
    Count Tromp-style rankable chess positions with the direct port.

    # Returns
    ---------
    - `result`: Case counts, total count, and loop counters.
    """

    white_to_move = 0
    case_counts = []
    army_pair_cases = 0
    guard_passing_cases = 0
    pawn_terms = 0
    for fixed_white_rooks, fixed_black_rooks, en_passant in _CASES:
        raw_count, iteration_counts = count_case_without_multipliers_direct(
            fixed_white_rooks,
            fixed_black_rooks,
            en_passant,
        )
        multiplier = (
            fixed_rook_multiplier(fixed_white_rooks)
            * fixed_rook_multiplier(fixed_black_rooks)
            * en_passant_multiplier(en_passant)
        )
        positions = raw_count * multiplier
        white_to_move += positions
        case_counts.append(
            CaseCount(
                fixed_white_rooks=fixed_white_rooks,
                fixed_black_rooks=fixed_black_rooks,
                en_passant=en_passant,
                positions=positions,
            )
        )
        army_pair_cases += iteration_counts.army_pair_cases
        guard_passing_cases += iteration_counts.guard_passing_army_pair_cases
        pawn_terms += iteration_counts.pawn_distribution_summation_terms
    return CountResult(
        case_counts=tuple(case_counts),
        total_positions=2 * white_to_move,
        iteration_counts=IterationCounts(
            army_pair_cases=army_pair_cases,
            guard_passing_army_pair_cases=guard_passing_cases,
            pawn_distribution_summation_terms=pawn_terms,
        ),
    )


@cache
def count_positions_grouped() -> CountResult:
    """
    Count Tromp-style rankable chess positions with grouped army coefficients.

    # Returns
    ---------
    - `result`: Case counts, conceptual counters, and grouped loop counters.
    """

    white_to_move = 0
    case_counts = []
    grouped_army_pair_cases = 0
    grouped_guard_passing_cases = 0
    grouped_pawn_terms = 0
    for fixed_white_rooks, fixed_black_rooks, en_passant in _CASES:
        raw_count, grouped_iteration_counts = count_case_without_multipliers_grouped(
            fixed_white_rooks,
            fixed_black_rooks,
            en_passant,
        )
        multiplier = (
            fixed_rook_multiplier(fixed_white_rooks)
            * fixed_rook_multiplier(fixed_black_rooks)
            * en_passant_multiplier(en_passant)
        )
        positions = raw_count * multiplier
        white_to_move += positions
        case_counts.append(
            CaseCount(
                fixed_white_rooks=fixed_white_rooks,
                fixed_black_rooks=fixed_black_rooks,
                en_passant=en_passant,
                positions=positions,
            )
        )
        grouped_army_pair_cases += grouped_iteration_counts.army_pair_cases
        grouped_guard_passing_cases += (
            grouped_iteration_counts.guard_passing_army_pair_cases
        )
        grouped_pawn_terms += (
            grouped_iteration_counts.pawn_distribution_summation_terms
        )
    return CountResult(
        case_counts=tuple(case_counts),
        total_positions=2 * white_to_move,
        iteration_counts=IterationCounts(
            army_pair_cases=EXPECTED_ARMY_PAIR_CASES,
            guard_passing_army_pair_cases=EXPECTED_GUARD_PASSING_ARMY_PAIR_CASES,
            pawn_distribution_summation_terms=EXPECTED_PAWN_DISTRIBUTION_SUMMATION_TERMS,
        ),
        grouped_iteration_counts=IterationCounts(
            army_pair_cases=grouped_army_pair_cases,
            guard_passing_army_pair_cases=grouped_guard_passing_cases,
            pawn_distribution_summation_terms=grouped_pawn_terms,
        ),
    )


def count_positions() -> CountResult:
    """
    Count Tromp-style rankable chess positions with the optimized implementation.

    # Returns
    ---------
    - `result`: Case counts, total count, and loop counters.
    """

    return count_positions_grouped()


def format_count_result(result: CountResult, *, include_iterations: bool = True) -> str:
    """
    Format the count result in the style of `CountChess.hs`.

    # Parameters
    ------------
    - `result`: Result returned by `count_positions`.
    - `include_iterations`: Whether to append loop-count diagnostics.

    # Returns
    ---------
    - `text`: Display text for terminal output.
    """

    lines = [
        (
            f"fixwr={case_count.fixed_white_rooks} "
            f"fixbr={case_count.fixed_black_rooks} "
            f"ep={case_count.en_passant} "
            f"{case_count.positions}"
        )
        for case_count in result.case_counts
    ]
    lines.append(
        "Tromp reported total (diagnostic reproduction): "
        f"{result.total_positions}"
    )
    if include_iterations:
        iteration_counts = result.iteration_counts
        lines.extend(
            [
                f"army pair cases: {iteration_counts.army_pair_cases}",
                (
                    "guard-passing army pair cases: "
                    f"{iteration_counts.guard_passing_army_pair_cases}"
                ),
                (
                    "pawn-distribution summation terms: "
                    f"{iteration_counts.pawn_distribution_summation_terms}"
                ),
            ]
        )
        if result.grouped_iteration_counts is not None:
            grouped_iteration_counts = result.grouped_iteration_counts
            lines.extend(
                [
                    f"grouped army pair cases: {grouped_iteration_counts.army_pair_cases}",
                    (
                        "grouped guard-passing army pair cases: "
                        f"{grouped_iteration_counts.guard_passing_army_pair_cases}"
                    ),
                    (
                        "grouped pawn-distribution summation terms: "
                        f"{grouped_iteration_counts.pawn_distribution_summation_terms}"
                    ),
                ]
            )
    return "\n".join(lines)


def main() -> None:
    """Print the full count and loop counters."""

    print(format_count_result(count_positions()))
    quotient = same_constraint_direct_bound()
    coverage_safe = coverage_safe_direct_bound()
    coverage_ratio = Decimal(coverage_safe.enriched_position_bound) / (
        PUBLISHED_CHINCHALKAR_POSITION_BOUND
    )
    print(
        "same-constraint direct quotient: "
        f"{quotient.enriched_position_bound}"
    )
    print(
        "coverage-safe direct bound: "
        f"{coverage_safe.enriched_position_bound}"
    )
    print(
        "Chinchalkar published upper bound (approximately): "
        f"{PUBLISHED_CHINCHALKAR_POSITION_BOUND}"
    )
    print(
        "coverage_safe / Chinchalkar_bound: "
        f"{coverage_ratio:.6E}"
    )
    print(
        "Tromp reported count (diagnostic, not coverage-safe): "
        f"{TROMP_REPORTED_POSITION_COUNT}"
    )


class Test:
    """Focused tests for the CountChess port."""

    def physical_arrangement_count_matches_direct_egf(self) -> None:
        assert physical_arrangement_count() == EXPECTED_PHYSICAL_ARRANGEMENT_COUNT
        assert (
            physical_arrangement_count_for_fixed_rooks(0, 0)
            == EXPECTED_PHYSICAL_ARRANGEMENT_COUNT
        )

    def fixed_rook_physical_arrangement_cases_are_symmetric_and_decreasing(
        self,
    ) -> None:
        cases = tuple(
            tuple(
                physical_arrangement_count_for_fixed_rooks(
                    white_fixed_rooks,
                    black_fixed_rooks,
                )
                for black_fixed_rooks in range(3)
            )
            for white_fixed_rooks in range(3)
        )
        assert all(
            cases[white][black] == cases[black][white]
            for white in range(3)
            for black in range(3)
        )
        assert all(
            cases[white][0] > cases[white][1] > cases[white][2]
            for white in range(3)
        )
        assert cases[2][2] == 78051360014292267825056198807838982328371051

    def castling_aware_physical_arrangement_count_matches_verified_total(
        self,
    ) -> None:
        assert tuple(fixed_rook_multiplier(count) for count in range(3)) == (
            1,
            2,
            1,
        )
        total = castling_aware_physical_arrangement_count()
        assert total == EXPECTED_CASTLING_AWARE_PHYSICAL_ARRANGEMENT_COUNT
        assert EXPECTED_PHYSICAL_ARRANGEMENT_COUNT < total
        assert total < 16 * EXPECTED_PHYSICAL_ARRANGEMENT_COUNT

    def pawn_count_promotion_budget_matches_verified_intermediate_bound(
        self,
    ) -> None:
        result = pawn_count_promotion_budget_bound()
        assert result.diagram_bound == EXPECTED_PAWN_COUNT_BUDGET_DIAGRAM_BOUND
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_PAWN_COUNT_BUDGET_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_CASTLING_ANNOTATED_PAWN_COUNT_BUDGET_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_CASTLING_ANNOTATED_PAWN_COUNT_BUDGET_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_PAWN_COUNT_BUDGET_POSITION_BOUND
        )
        assert result.enriched_position_bound > TROMP_REPORTED_POSITION_COUNT

    def non_opposed_file_capture_floor_matches_verified_intermediate_bound(
        self,
    ) -> None:
        result = non_opposed_file_capture_bound()
        assert (
            result.diagram_bound
            == EXPECTED_NON_OPPOSED_FILE_CAPTURE_DIAGRAM_BOUND
        )
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_NON_OPPOSED_FILE_CAPTURE_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_CASTLING_ANNOTATED_NON_OPPOSED_FILE_CAPTURE_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_CASTLING_ANNOTATED_NON_OPPOSED_FILE_CAPTURE_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_NON_OPPOSED_FILE_CAPTURE_POSITION_BOUND
        )
        assert result.enriched_position_bound < EXPECTED_PAWN_COUNT_BUDGET_POSITION_BOUND
        assert result.enriched_position_bound > TROMP_REPORTED_POSITION_COUNT

    def fixed_rook_material_polynomial_removes_fixed_castling_pieces(
        self,
    ) -> None:
        expected = (Fraction(1), Fraction(1))
        doubleton_factor = (Fraction(1), Fraction(1), Fraction(1, 2))
        expected = _multiply_polynomials(expected, doubleton_factor)
        expected = _multiply_polynomials(expected, doubleton_factor)
        assert (
            one_color_non_pawn_polynomial_visible_promotions(
                0,
                fixed_rooks=2,
            )
            == expected
        )

    def zero_fixed_rooks_reproduce_unannotated_pawn_bounds(self) -> None:
        assert (
            promotion_aware_strip_diagram_bound_for_fixed_rooks(0, 0)
            == EXPECTED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND
        )
        assert (
            cylindrical_cone_valid_diagram_bound_for_fixed_rooks(0, 0)
            == EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND
        )
        assert (
            promotion_aware_en_passant_state_bound_for_fixed_rooks(0, 0)
            == EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND
        )

    def castling_conditioning_tightens_the_pawn_state_lift(self) -> None:
        strip_diagrams = castling_annotated_promotion_aware_strip_diagram_bound()
        cone_diagrams = (
            castling_annotated_cylindrical_cone_valid_diagram_bound()
        )
        en_passant_states = castling_annotated_en_passant_state_bound()
        assert (
            strip_diagrams
            == EXPECTED_CASTLING_ANNOTATED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND
        )
        assert (
            cone_diagrams
            == EXPECTED_CASTLING_ANNOTATED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND
        )
        assert (
            en_passant_states
            == EXPECTED_CASTLING_ANNOTATED_EN_PASSANT_STATE_BOUND
        )
        assert EXPECTED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND < strip_diagrams
        assert strip_diagrams < 16 * EXPECTED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND
        assert EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND < cone_diagrams
        assert cone_diagrams < 16 * EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND
        assert EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND < en_passant_states
        assert en_passant_states < 16 * EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND
        assert castling_aware_position_bound(
            cone_diagrams,
            en_passant_states,
        ) < en_passant_aware_position_bound(
            EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND,
            EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND,
        )

    def case_counts_match_tromp_output(self) -> None:
        expected_counts = (
            4317116501858047620299900728599356147494556640,
            31999595200733582973106880061728861929069928,
            6922142764395483618137561107749568789790148,
            54444384271688044810990508417111948991768,
            136530769984693307040227830128737122354029,
            1035365889143551932685537903363800096422,
            6922142764395483618137561107749568789790148,
            54308353407259673025385006313129004055128,
            11745419798256512510493235052589222172668,
            98172517157950055940864091510815802248,
            235958281122206691085936171885340863152,
            1903336650826558863672909067902430108,
            136530769984693307040227830128737122354029,
            1028637537652354045548219736317757984742,
            235958281122206691085936171885340863152,
            1895642836539897140574420164647093916,
            4729971278292293446735355275667009679,
            36635290891989131864827262732080222,
        )
        assert (
            tuple(case.positions for case in count_positions().case_counts)
            == expected_counts
        )
        assert (
            tuple(case.positions for case in count_positions_direct().case_counts)
            == expected_counts
        )

    def iteration_counts_match_loop_instrumentation(self) -> None:
        iteration_counts = count_positions_direct().iteration_counts
        assert iteration_counts.army_pair_cases == EXPECTED_ARMY_PAIR_CASES
        assert (
            iteration_counts.guard_passing_army_pair_cases
            == EXPECTED_GUARD_PASSING_ARMY_PAIR_CASES
        )
        assert (
            iteration_counts.pawn_distribution_summation_terms
            == EXPECTED_PAWN_DISTRIBUTION_SUMMATION_TERMS
        )

    def grouped_iteration_counts_match_optimized_haskell(self) -> None:
        grouped_iteration_counts = count_positions_grouped().grouped_iteration_counts
        assert grouped_iteration_counts is not None
        assert (
            grouped_iteration_counts.army_pair_cases
            == EXPECTED_GROUPED_ARMY_PAIR_CASES
        )
        assert (
            grouped_iteration_counts.guard_passing_army_pair_cases
            == EXPECTED_GROUPED_GUARD_PASSING_ARMY_PAIR_CASES
        )
        assert (
            grouped_iteration_counts.pawn_distribution_summation_terms
            == EXPECTED_GROUPED_PAWN_DISTRIBUTION_SUMMATION_TERMS
        )

    def pawn_term_counter_matches_en_passant_branch_shape(self) -> None:
        assert pawn_distribution_summation_terms(0, 3) == 13
        assert pawn_distribution_summation_terms(1, 0) == 1
        assert pawn_distribution_summation_terms(1, 1) == 6
        assert pawn_distribution_summation_terms(1, 2) == 12

    def total_positions_match_tromp_output(self) -> None:
        assert count_positions().total_positions == TROMP_REPORTED_POSITION_COUNT
        assert count_positions_direct().total_positions == TROMP_REPORTED_POSITION_COUNT
        assert count_positions_grouped().total_positions == TROMP_REPORTED_POSITION_COUNT

    def matching_state_adds_one_compatible_file_per_pawn(self) -> None:
        full_file_advance = _advance_matching_state(
            _INITIAL_MATCHING_STATE,
            _FILE_MASK,
        )
        assert _matching_state_pawn_count(full_file_advance) == 1
        assert full_file_advance.bit_count() == 8

    def cone_coefficients_have_basic_symmetries(self) -> None:
        coefficients = cone_pawn_coefficients()
        assert coefficients[0][0] == 1
        assert coefficients[1][0] == coefficients[0][1]
        assert coefficients[1][0] > 48
        for white_pawns in range(9):
            for black_pawns in range(9):
                assert coefficients[white_pawns][black_pawns] == coefficients[
                    black_pawns
                ][white_pawns]

    def cylindrical_cone_counts_are_bounded_by_raw_strip_counts(self) -> None:
        coefficients = CYLINDRICAL_CONE_VALID_ONE_COLOR_PAWN_COUNTS
        assert sum(coefficients) == 463399659
        for pawns, count in enumerate(coefficients):
            assert count <= math.comb(48, pawns)

    def cylindrical_joint_pawn_bound_is_symmetric_and_excludes_some_conflicts(
        self,
    ) -> None:
        bound = cylindrical_cone_valid_joint_pawn_bound(8, 7)
        reverse_bound = cylindrical_cone_valid_joint_pawn_bound(7, 8)
        independent = (
            CYLINDRICAL_CONE_VALID_ONE_COLOR_PAWN_COUNTS[8]
            * CYLINDRICAL_CONE_VALID_ONE_COLOR_PAWN_COUNTS[7]
        )
        assert bound == reverse_bound
        assert 0 < bound < independent
        for white_pawns in range(9):
            for black_pawns in range(9):
                assert cylindrical_cone_valid_joint_pawn_bound(
                    white_pawns,
                    black_pawns,
                ) == cylindrical_cone_valid_joint_pawn_bound(
                    black_pawns,
                    white_pawns,
                )

    def en_passant_pawn_states_count_targets_not_capturers(self) -> None:
        assert black_to_move_en_passant_pawn_state_count(0, 1) == 0
        assert black_to_move_en_passant_pawn_state_count(1, 0) == 0
        assert black_to_move_en_passant_pawn_state_count(1, 1) == 14
        assert black_to_move_en_passant_pawn_state_count(1, 2) == 610

    def tromp_en_passant_capacity_matches_every_special_file_class(
        self,
    ) -> None:
        target_options = _tromp_support_file_options(
            _EN_PASSANT_TARGET_FILE,
        )
        adjacent_options = _tromp_support_file_options(
            _EN_PASSANT_ADJACENT_FILE,
        )
        for target_option in target_options:
            target_support = target_option[2:5]
            for left_option in adjacent_options:
                left_support = left_option[2:5]
                for right_option in adjacent_options:
                    right_support = right_option[2:5]
                    total_opposed_files = sum(
                        int(option[3])
                        for option in (
                            target_option,
                            left_option,
                            right_option,
                        )
                    )
                    explicit_capacities = []
                    if left_support[0]:
                        explicit_capacities.append(
                            int(target_support[2])
                            + int(left_support[2])
                            + int(right_support[1])
                        )
                    if right_support[0]:
                        explicit_capacities.append(
                            int(target_support[2])
                            + int(right_support[2])
                            + int(left_support[1])
                        )
                    expected = (
                        max(explicit_capacities)
                        if explicit_capacities
                        else None
                    )
                    assert _tromp_en_passant_capacity(
                        total_opposed_files,
                        target_support,
                        left_support,
                        right_support,
                    ) == expected

    def legal_en_passant_counterexample_loses_one_tromp_witness(self) -> None:
        assert _tromp_en_passant_capacity(
            7,
            (False, True, False),
            (True, False, False),
            _EMPTY_SPECIAL_FILE_SUPPORT,
        ) == 6

    def tromp_image_en_passant_table_counts_each_target_state_once(
        self,
    ) -> None:
        table = tromp_image_en_passant_pawn_table()
        for white_pawns in range(9):
            for black_pawns in range(9):
                assert sum(
                    pawn_class.count
                    for pawn_class in table
                    if pawn_class.white_pawns == white_pawns
                    and pawn_class.black_pawns == black_pawns
                ) == black_to_move_en_passant_pawn_state_count(
                    white_pawns,
                    black_pawns,
                )

    def same_constraint_direct_quotient_matches_haskell(self) -> None:
        result = same_constraint_direct_bound()
        assert result.diagram_bound == EXPECTED_SAME_CONSTRAINT_DIAGRAM_BOUND
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_SAME_CONSTRAINT_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_SAME_CONSTRAINT_CASTLING_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_SAME_CONSTRAINT_CASTLING_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_SAME_CONSTRAINT_POSITION_BOUND
        )
        assert result.enriched_position_bound < TROMP_REPORTED_POSITION_COUNT
        assert (
            EXPECTED_PROMOTION_AWARE_STRIP_POSITION_BOUND
            < result.enriched_position_bound
        )

    def coverage_safe_direct_bound_matches_haskell(self) -> None:
        result = coverage_safe_direct_bound()
        quotient = same_constraint_direct_bound()
        assert result.diagram_bound == EXPECTED_SAME_CONSTRAINT_DIAGRAM_BOUND
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_COVERAGE_SAFE_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_SAME_CONSTRAINT_CASTLING_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_COVERAGE_SAFE_CASTLING_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_COVERAGE_SAFE_POSITION_BOUND
        )
        assert quotient.enriched_position_bound < result.enriched_position_bound
        assert result.enriched_position_bound < TROMP_REPORTED_POSITION_COUNT

    def coverage_safe_bound_improves_published_baseline(self) -> None:
        getcontext().prec = 32
        ratio = Decimal(EXPECTED_COVERAGE_SAFE_POSITION_BOUND) / (
            PUBLISHED_CHINCHALKAR_POSITION_BOUND
        )
        assert Decimal(EXPECTED_COVERAGE_SAFE_POSITION_BOUND) < (
            PUBLISHED_CHINCHALKAR_POSITION_BOUND
        )
        assert Decimal("0.4837178112") < ratio < Decimal("0.4837178113")

    def strip_en_passant_table_projects_to_raw_target_counts(self) -> None:
        projected: Counter[tuple[int, int]] = Counter()
        for pawn_class in two_color_strip_en_passant_pawn_table():
            assert pawn_class.count > 0
            assert 1 <= pawn_class.white_pawns <= 8
            assert 1 <= pawn_class.black_pawns <= 8
            projected[
                pawn_class.white_pawns,
                pawn_class.black_pawns,
            ] += pawn_class.count

        for white_pawns in range(9):
            for black_pawns in range(9):
                assert projected[white_pawns, black_pawns] == (
                    black_to_move_en_passant_pawn_state_count(
                        white_pawns,
                        black_pawns,
                    )
                )

        single_pawn_classes = tuple(
            pawn_class
            for pawn_class in two_color_strip_en_passant_pawn_table()
            if pawn_class.white_pawns == pawn_class.black_pawns == 1
        )
        assert sum(pawn_class.count for pawn_class in single_pawn_classes) == 14
        assert all(
            pawn_class.white_missing_files == 7
            and pawn_class.black_missing_files == 7
            and pawn_class.white_stack_captures == 0
            and pawn_class.black_stack_captures == 0
            for pawn_class in single_pawn_classes
        )

    def en_passant_pawn_bound_is_bounded_by_strip_and_cone_counts(self) -> None:
        for white_pawns in range(9):
            for black_pawns in range(9):
                raw_bound = black_to_move_en_passant_pawn_state_count(
                    white_pawns,
                    black_pawns,
                )
                cone_bound = min(white_pawns, 2 * black_pawns, 8) * (
                    cylindrical_cone_valid_joint_pawn_bound(
                        white_pawns,
                        black_pawns,
                    )
                )
                bound = cylindrical_cone_valid_en_passant_pawn_bound(
                    white_pawns,
                    black_pawns,
                )
                assert bound <= raw_bound
                assert bound <= cone_bound
                assert bound == raw_bound

    def canonical_en_passant_bound_matches_verified_result(self) -> None:
        assert (
            promotion_aware_en_passant_state_bound()
            == EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND
        )
        assert (
            promotion_aware_en_passant_state_bound_for_pawn_counts(8, 8)
            == 2609306275549876938277611435954724636800
        )

    def cylindrical_cone_bound_matches_verified_result(self) -> None:
        result = cylindrical_cone_valid_bound()
        assert result.diagram_bound == EXPECTED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_PROMOTION_AWARE_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_CASTLING_ANNOTATED_CYLINDRICAL_CONE_VALID_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_CASTLING_ANNOTATED_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_CYLINDRICAL_CONE_VALID_POSITION_BOUND
        )
        assert 2 * result.diagram_bound < result.enriched_position_bound
        assert result.enriched_position_bound < en_passant_aware_position_bound(
            result.diagram_bound,
            result.canonical_en_passant_state_bound,
        )
        assert result.enriched_position_bound > TROMP_REPORTED_POSITION_COUNT

    def cylindrical_cone_bound_applies_the_promotion_material_guard(self) -> None:
        count_only_bound = sum(
            cylindrical_cone_valid_joint_pawn_bound(white_pawns, black_pawns)
            * non_pawn_arrangement_count(white_pawns, black_pawns)
            for white_pawns in range(9)
            for black_pawns in range(9)
        )
        assert cylindrical_cone_valid_diagram_bound() < count_only_bound

    def full_pawn_cone_slice_has_only_the_zero_promotion_branch(self) -> None:
        promotion_aware = non_pawn_arrangement_count_with_joint_capture_budget(
            white_pawns=8,
            white_promotions=0,
            black_pawns=8,
            black_promotions=0,
            white_missing_files=0,
            black_missing_files=0,
            white_stack_captures=0,
            black_stack_captures=0,
        )
        assert promotion_aware == non_pawn_arrangement_count(8, 8)

    def en_passant_origin_and_transit_squares_remain_empty(self) -> None:
        unrestricted = non_pawn_arrangement_count_with_joint_capture_budget(
            8,
            0,
            8,
            0,
            0,
            0,
            0,
            0,
        )
        en_passant = non_pawn_arrangement_count_with_joint_capture_budget(
            8,
            0,
            8,
            0,
            0,
            0,
            0,
            0,
            reserved_empty_squares=2,
        )
        assert 0 < en_passant < unrestricted

    def non_pawn_arrangement_count_is_integral_and_monotone_in_pawns(self) -> None:
        assert non_pawn_arrangement_count(0, 0) > non_pawn_arrangement_count(1, 0)
        assert non_pawn_arrangement_count(1, 0) == non_pawn_arrangement_count(0, 1)

    def promotion_guard_accepts_the_eight_capture_sixteen_promotion_extreme(
        self,
    ) -> None:
        assert (
            minimum_required_opposed_files(
                white_pawns=0,
                white_promotions=8,
                black_pawns=0,
                black_promotions=8,
                white_pieces=12,
                black_pieces=12,
            )
            == 0
        )

    def promotion_guard_rejects_more_traffic_than_captures_can_support(
        self,
    ) -> None:
        assert (
            minimum_required_opposed_files(
                white_pawns=0,
                white_promotions=8,
                black_pawns=0,
                black_promotions=8,
                white_pieces=13,
                black_pieces=13,
            )
            is None
        )

    def opposed_file_requires_a_white_pawn_below_a_black_pawn(self) -> None:
        assert _file_has_opposed_pawns(
            (_WHITE_PAWN, _EMPTY_SQUARE, _BLACK_PAWN, 0, 0, 0),
        )
        assert not _file_has_opposed_pawns(
            (_BLACK_PAWN, _EMPTY_SQUARE, _WHITE_PAWN, 0, 0, 0),
        )
        assert not _file_has_opposed_pawns(
            (_WHITE_PAWN, _EMPTY_SQUARE, _WHITE_PAWN, 0, 0, 0),
        )

    def non_opposed_file_capture_floor_counts_every_non_opposed_file(
        self,
    ) -> None:
        assert minimum_captures_for_non_opposed_files(8) == 0
        assert minimum_captures_for_non_opposed_files(7) == 1
        assert minimum_captures_for_non_opposed_files(6) == 1
        assert minimum_captures_for_non_opposed_files(0) == 4

        all_empty = next(
            pawn_class
            for pawn_class in two_color_opposed_file_pawn_table()
            if pawn_class.white_pawns == 0 and pawn_class.black_pawns == 0
        )
        assert all_empty.opposed_files == 0
        assert all_empty.count == 1

        white_only = sum(
            pawn_class.count
            for pawn_class in two_color_opposed_file_pawn_table()
            if pawn_class.white_pawns == 1
            and pawn_class.black_pawns == 0
            and pawn_class.opposed_files == 0
        )
        assert white_only == 48

    def opposed_file_tables_preserve_raw_pawn_count_projections(self) -> None:
        ordinary = two_color_opposed_file_pawn_table()
        en_passant = two_color_opposed_file_en_passant_pawn_table()
        for white_pawns in range(9):
            for black_pawns in range(9):
                assert sum(
                    pawn_class.count
                    for pawn_class in ordinary
                    if pawn_class.white_pawns == white_pawns
                    and pawn_class.black_pawns == black_pawns
                ) == choose2(48, white_pawns, black_pawns)
                assert sum(
                    pawn_class.count
                    for pawn_class in en_passant
                    if pawn_class.white_pawns == white_pawns
                    and pawn_class.black_pawns == black_pawns
                ) == black_to_move_en_passant_pawn_state_count(
                    white_pawns,
                    black_pawns,
                )

    def opposed_file_classes_partition_every_local_assignment(self) -> None:
        options = _strip_file_options(_ORDINARY_FILE)
        for white_pawns in range(7):
            for black_pawns in range(7 - white_pawns):
                matching = tuple(
                    option
                    for option in options
                    if option[0] == white_pawns and option[1] == black_pawns
                )
                assert sum(option[4] for option in matching) == choose2(
                    6,
                    white_pawns,
                    black_pawns,
                )
                opposed = sum(option[4] for option in matching if option[3])
                if white_pawns and black_pawns:
                    assert opposed == (
                        choose2(6, white_pawns, black_pawns)
                        - math.comb(6, white_pawns + black_pawns)
                    )
                else:
                    assert opposed == 0

    def edge_stacking_capture_cost_matches_triangular_bound(self) -> None:
        assert tuple(edge_stacking_capture_cost(pawns) for pawns in range(7)) == (
            0,
            0,
            1,
            3,
            6,
            10,
            15,
        )

    def edge_aware_stacking_pawn_table_tracks_edge_file_counts(self) -> None:
        table = one_color_edge_aware_stacking_pawn_table()
        assert table[6][6][15] == 2
        assert table[6][0][9] == 6
        assert table[8][5][11] == 32400

    def promotion_aware_pawn_table_projects_to_strip_pawn_count(self) -> None:
        table = one_color_promotion_aware_pawn_table()
        stacking_table = one_color_edge_aware_stacking_pawn_table()
        for pawns in range(9):
            for edge_pawns in range(9):
                expected_count = sum(stacking_table[pawns][edge_pawns])
                for promotions in range(9):
                    count = sum(table[pawns][edge_pawns][promotions])
                    if promotions <= 8 - pawns:
                        assert count == expected_count
                    else:
                        assert count == 0

    def edge_aware_pawn_table_projects_to_feasible_strip_pawn_count(self) -> None:
        table = one_color_edge_aware_stacking_pawn_table()
        for pawns in range(9):
            count = sum(sum(capture_row) for capture_row in table[pawns])
            assert count <= math.comb(48, pawns)

    def two_color_pawn_table_excludes_same_square_conflicts(self) -> None:
        table = two_color_stacking_pawn_table()
        one_each_count = sum(
            pawn_class.count
            for pawn_class in table
            if pawn_class.white_pawns == 1 and pawn_class.black_pawns == 1
        )
        assert one_each_count == choose2(48, 1, 1)

    def two_color_pawn_table_tracks_missing_file_counts(self) -> None:
        table = two_color_stacking_pawn_table()
        empty_classes = tuple(
            pawn_class
            for pawn_class in table
            if pawn_class.white_pawns == 0 and pawn_class.black_pawns == 0
        )
        assert len(empty_classes) == 1
        assert empty_classes[0].white_missing_files == 8
        assert empty_classes[0].black_missing_files == 8
        assert empty_classes[0].count == 1

        white_singletons = sum(
            pawn_class.count
            for pawn_class in table
            if pawn_class.white_pawns == 8
            and pawn_class.black_pawns == 0
            and pawn_class.white_missing_files == 0
            and pawn_class.black_missing_files == 8
            and pawn_class.white_stack_captures == 0
            and pawn_class.black_stack_captures == 0
        )
        assert white_singletons == 6**8

        white_edge_stacks = sum(
            pawn_class.count
            for pawn_class in table
            if pawn_class.white_pawns == 6
            and pawn_class.black_pawns == 0
            and pawn_class.white_edge_pawns == 6
            and pawn_class.black_edge_pawns == 0
            and pawn_class.white_missing_files == 7
            and pawn_class.black_missing_files == 8
            and pawn_class.white_stack_captures == 15
            and pawn_class.black_stack_captures == 0
        )
        assert white_edge_stacks == 2

    def two_color_pawn_table_is_bounded_by_raw_strip_arrangements(self) -> None:
        table = two_color_stacking_pawn_table()
        for white_pawns in range(9):
            for black_pawns in range(9):
                count = sum(
                    pawn_class.count
                    for pawn_class in table
                    if pawn_class.white_pawns == white_pawns
                    and pawn_class.black_pawns == black_pawns
                )
                assert count <= choose2(48, white_pawns, black_pawns)

    def missing_files_tighten_joint_capture_budget(self) -> None:
        loose_count = non_pawn_arrangement_count_with_joint_capture_budget(
            8,
            0,
            8,
            0,
            0,
            0,
            0,
            0,
        )
        tightened_count = non_pawn_arrangement_count_with_joint_capture_budget(
            8,
            0,
            8,
            0,
            1,
            0,
            0,
            0,
        )
        assert 0 < tightened_count < loose_count

    def no_visible_promotions_match_original_piece_polynomial(self) -> None:
        expected = (Fraction(0), Fraction(1))
        expected = _multiply_polynomials(expected, (Fraction(1), Fraction(1)))
        minor_or_rook_factor = (Fraction(1), Fraction(1), Fraction(1, 2))
        for _ in range(3):
            expected = _multiply_polynomials(expected, minor_or_rook_factor)
        assert one_color_non_pawn_polynomial_visible_promotions(0) == expected

    def no_promotion_diagram_specialization(self) -> None:
        assert no_promotion_diagram_bound() == EXPECTED_NO_PROMOTION_DIAGRAM_BOUND

    def visible_promotion_polynomial_does_not_count_with_replacement(self) -> None:
        polynomial = one_color_non_pawn_polynomial_visible_promotions(1)
        assert polynomial[2] == 0
        assert polynomial[3] == Fraction(1, 2)

    def exact_promotion_polynomials_sum_to_old_non_pawn_polynomial(self) -> None:
        for pawns in range(9):
            assert one_color_non_pawn_polynomial(pawns) == _sum_polynomials(
                tuple(
                    one_color_non_pawn_polynomial_exact_promotions(
                        pawns,
                        promotions,
                    )
                    for promotions in range(9 - pawns)
                )
            )

    def promotion_aware_strip_bound_is_a_state_enrichment_of_the_diagram_bound(
        self,
    ) -> None:
        result = promotion_aware_strip_bound()
        mixed_result = promotion_aware_mixed_strip_cone_bound()
        assert result.diagram_bound == EXPECTED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND
        assert result.diagram_bound == mixed_result.diagram_bound
        assert result.castling_annotated_diagram_bound == (
            mixed_result.castling_annotated_diagram_bound
        )
        assert result.canonical_en_passant_state_bound < (
            mixed_result.canonical_en_passant_state_bound
        )
        assert result.castling_annotated_canonical_en_passant_state_bound < (
            mixed_result.castling_annotated_canonical_en_passant_state_bound
        )
        assert result.enriched_position_bound < mixed_result.enriched_position_bound
        assert (
            mixed_result.enriched_position_bound
            == EXPECTED_MIXED_PROMOTION_AWARE_STRIP_POSITION_BOUND
        )
        assert (
            result.canonical_en_passant_state_bound
            == EXPECTED_PROMOTION_AWARE_STRIP_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.castling_annotated_diagram_bound
            == EXPECTED_CASTLING_ANNOTATED_PROMOTION_AWARE_STRIP_DIAGRAM_BOUND
        )
        assert (
            result.castling_annotated_canonical_en_passant_state_bound
            == EXPECTED_CASTLING_ANNOTATED_PROMOTION_AWARE_STRIP_EN_PASSANT_STATE_BOUND
        )
        assert (
            result.enriched_position_bound
            == EXPECTED_PROMOTION_AWARE_STRIP_POSITION_BOUND
        )
        assert 2 * result.diagram_bound < result.enriched_position_bound
        assert result.enriched_position_bound < en_passant_aware_position_bound(
            result.diagram_bound,
            result.canonical_en_passant_state_bound,
        )
        assert result.enriched_position_bound < TROMP_REPORTED_POSITION_COUNT

    def cone_conditioned_bound_is_a_state_enrichment_of_the_diagram_bound(self) -> None:
        result = cone_conditioned_bound()
        assert result.diagram_bound > 0
        assert (
            result.enriched_position_bound
            == castling_aware_position_bound(
                result.castling_annotated_diagram_bound,
                result.castling_annotated_canonical_en_passant_state_bound,
            )
        )
        assert result.enriched_position_bound < 288 * result.diagram_bound


def load_tests(
    loader: unittest.TestLoader,
    tests: unittest.TestSuite,
    pattern: str | None,
) -> unittest.TestSuite:
    """Expose the existing named checks to the standard-library test runner."""

    case = Test()
    return unittest.TestSuite(
        unittest.FunctionTestCase(getattr(case, name))
        for name, method in vars(Test).items()
        if not name.startswith("_") and callable(method)
    )


if __name__ == "__main__":
    result = unittest.TextTestRunner(verbosity=2).run(
        unittest.defaultTestLoader.loadTestsFromModule(__import__(__name__))
    )
    if not result.wasSuccessful():
        raise SystemExit(1)
    main()
