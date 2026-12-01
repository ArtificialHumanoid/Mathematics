"""Verify the perturbed-transition manuscript's finite witnesses and saved-count join.

This bounded audit does not regenerate the full pawn tables. It validates the
included source hashes and independently weights the promotion-allowing baseline and all
64 sixteen-pawn material branches using final inventories and binomial choices.
"""

from ast import literal_eval
from collections import defaultdict
from datetime import datetime, timezone
from fractions import Fraction
from functools import cache
from hashlib import sha256
from itertools import combinations, product
from math import comb, factorial
from pathlib import Path
import json
import re


ROOT = Path(__file__).resolve().parent
DATA = ROOT / "publication"
RECORDED_PRODUCER_PINS = {
    "CountChessDirect.hs": "1f07fa7a411144bf4b93da99716010ab6aa27b05e92bba94ce087160b2431542",
    "CountChessPawnExclusions.hs": "b58059f9116aee5e494126842d185f7fb79bd2a0ece17c7151df870138489feb",
    "CountChessGourionLanguage.hs": "b46d6309e5c406e105c19c55e8804cb8261b3b620d0188bc45b85b49a13aedf1",
}
PINS = {
    "CountChessPawnExclusions.hs": RECORDED_PRODUCER_PINS["CountChessPawnExclusions.hs"],
    "CountChessGourionLanguage.hs": RECORDED_PRODUCER_PINS["CountChessGourionLanguage.hs"],
    "publication/gourion_symbolic16_14.txt": "ac562a87396caba4c072c048eb57e97b9ef8103657880bfb27bb3bc6b1b46008",
    "publication/gourion_all16_safe_bounds.txt": "e132b99d856b25e5c639bfef267769e087d2c5f7c3aa38d40333c7801a592d42",
    "publication/mcdonagh_exclusion_bounds.txt": "92d60c6c9e67b2d7a6ad162b0c9be27850def752f70485848d719776b1cf245f"
}


def require(condition, message):
    if not condition:
        raise AssertionError(message)


def digest(path):
    return sha256(path.read_bytes()).hexdigest()


def source_provenance(verified_sources):
    """Compare recorded producer claims with already-verified included hashes."""
    return {
        "verified_current_sources": dict(verified_sources),
        "recorded_producer_claims": {
            name: {"recorded_sha256": pin,
                   "included_sha256": verified_sources.get(name),
                   "source_bytes_match": verified_sources.get(name) == pin}
            for name, pin in RECORDED_PRODUCER_PINS.items()
        },
        "historical_execution_verified": False,
    }


def reachable(initial, edges):
    result = set(initial)
    while True:
        larger = result | {v for u, v in edges if u in result}
        if larger == result:
            return result
        result = larger


def check_systems():
    first = {(0, 1), (1, 3)}
    second = {(0, 2), (2, 3)}
    require(reachable({0}, first) & reachable({0}, second) == {0, 3},
            "endpoint intersection")
    require(reachable({0}, first & second) == {0}, "common-path distinction")
    universe = range(4)
    # Exhaust all relations on a three-state system and all sound endpoint sets.
    pairs = list(product(range(3), repeat=2))
    cases = 0
    for bits in product((False, True), repeat=len(pairs)):
        relation = {pair for pair, keep in zip(pairs, bits) if keep}
        original = reachable({0}, relation)
        for mask in range(16):
            accepted = {x for x in universe if mask & (1 << x)}
            if not original <= accepted:
                continue
            saturated = {(u, v) for u, v in relation if u in accepted and v in accepted}
            saturated |= {(0, v) for v in accepted}
            require(reachable({0}, saturated) == accepted, "endpoint realization")
            cases += 1
    return cases


def check_pure_relaxations():
    universe = set(range(4))
    pairs = list(product(range(3), repeat=2))
    fixed_cases = closed_cases = extension_cases = projection_cases = 0
    for bits in product((False, True), repeat=len(pairs)):
        relation = {pair for pair, keep in zip(pairs, bits) if keep}
        original = reachable({0}, relation)
        embedded = {((0, u), (0, v)) for u, v in relation}
        original_copy = {(0, x) for x in original}
        require(reachable({(0, 0)}, embedded) == original_copy,
                "isolated tagged states preserve original reachability")
        for mask in range(16):
            accepted = {x for x in universe if mask & (1 << x)}
            if not original <= accepted:
                continue
            closed = all(v in accepted for u, v in relation if u in accepted)
            same_space = relation | {(0, x) for x in accepted}
            require((reachable({0}, same_space) == accepted) == closed,
                    "same-space pure realization requires transition closure")
            fixed_cases += 1
            closed_cases += closed

            # Only originally unreachable accepted states receive terminal copies.
            copies = {(1, x) for x in accepted - original}
            relaxed = embedded | {((0, 0), x) for x in copies}
            reached = reachable({(0, 0)}, relaxed)
            require(embedded <= relaxed, "pure relaxation retains every original edge")
            require(reached == original_copy | copies, "exact tagged reachable set")
            require({x for _, x in reached} == accepted and len(reached) == len(accepted),
                    "forgetting tags is a bijection onto the supplied set")
            extension_cases += 1
            for observation in product(range(2), repeat=4):
                require({observation[x] for _, x in reached}
                        == {observation[x] for x in accepted},
                        "tagged realization preserves arbitrary observation images")
                projection_cases += 1

    cycle = {(1, 2), (2, 1)}
    missing = [pair for pair in pairs if pair not in cycle]
    sizes = set()
    counterexample_cases = 0
    for bits in product((False, True), repeat=len(missing)):
        extension = cycle | {pair for pair, keep in zip(missing, bits) if keep}
        sizes.add(len(reachable({0}, extension)))
        counterexample_cases += 1
    require(sizes == {1, 3}, "no same-space pure relaxation realizes the bound two")
    return {"fixed_state_cases": fixed_cases, "closed_candidates": closed_cases,
            "tagged_extension_cases": extension_cases,
            "observation_projection_cases": projection_cases,
            "fixed_state_counterexample_extensions": counterexample_cases}


def squares(text):
    return tuple((ord(s[0]) - ord("a"), int(s[1])) for s in text.split())


def check_conditional_joins():
    universe = frozenset(range(3))
    subsets = [frozenset(x for x in universe if mask & (1 << x)) for mask in range(8)]
    cases = 0
    for reached in subsets:
        conditions = [(domain, allowed) for domain in subsets for allowed in subsets
                      if reached & domain <= allowed]
        for baseline in subsets:
            if not reached <= baseline:
                continue
            for (b1, a1), (b2, a2) in product(conditions, repeat=2):
                first = baseline & ((universe - b1) | a1)
                joined = first & ((universe - b2) | a2)
                require(reached <= joined <= first <= baseline, "guarded coverage and monotonicity")
                parts = []
                for active in product((False, True), repeat=2):
                    part = baseline
                    for selected, domain, allowed in zip(active, (b1, b2), (a1, a2)):
                        part = part & domain & allowed if selected else part - domain
                    parts.append(part)
                require(set().union(*parts) == joined and sum(map(len, parts)) == len(joined),
                        "disjoint applicability partition")
                indicator_count = sum(all(x not in domain or x in allowed
                                          for domain, allowed in ((b1, a1), (b2, a2)))
                                      for x in baseline)
                require(indicator_count == len(joined), "conditional Boolean product count")
                require(len(first) == len(baseline) - len(baseline & b1) + len(baseline & b1 & a1),
                        "single-domain replacement identity")
                cases += 1
    # A final-state test cannot certify a path restriction: the only route to 2
    # uses a forbidden earlier edge although the final edge is allowed.
    concrete = {(0, 1), (1, 2)}
    restricted = {(1, 2)}
    require(2 in reachable({0}, concrete) and 2 not in reachable({0}, restricted),
            "endpoint appearance is not a history certificate")
    return cases


def origins(pawns, color):
    assignments = {0}
    for file, rank in pawns:
        distance = rank - 2 if color == 0 else 7 - rank
        options = range(max(0, file - distance), min(7, file + distance) + 1)
        assignments = {used | (1 << origin) for used in assignments for origin in options
                       if not used & (1 << origin)}
    return bool(assignments)


def words(white, black):
    require(not set(white) & set(black), "joint square occupancy")
    return tuple(tuple(color for _, color in sorted(
        [(rank, 0) for f, rank in white if f == file]
        + [(rank, 1) for f, rank in black if f == file])) for file in range(8))


def opposed(files):
    return sum(any(a == 0 and b == 1 for a, b in zip(word, word[1:])) for word in files)


def replace(files, changes):
    result = list(files)
    for file, word in changes:
        result[file] = word
    return tuple(result)


def capture_children(material, files):
    for attacker in (0, 1):
        victim = 1 - attacker
        if material[victim] > 1:
            next_material = list(material)
            next_material[victim] -= 1
            yield tuple(next_material), files
            for source, word in enumerate(files):
                for index, pawn in enumerate(word):
                    if pawn != attacker:
                        continue
                    for target in (source - 1, source + 1):
                        if target not in range(8) or len(files[target]) == 6:
                            continue
                        for position in range(len(files[target]) + 1):
                            target_word = files[target]
                            yield tuple(next_material), replace(files, (
                                (source, word[:index] + word[index + 1:]),
                                (target, target_word[:position] + (attacker,) + target_word[position:])))
        if material[victim + 2] == 0:
            continue
        next_material = list(material)
        next_material[victim + 2] -= 1
        for target, target_word in enumerate(files):
            for position, pawn in enumerate(target_word):
                if pawn != victim:
                    continue
                yield tuple(next_material), replace(files, (
                    (target, target_word[:position] + target_word[position + 1:]),))
                for source in (target - 1, target + 1):
                    if source not in range(8):
                        continue
                    for index, moving in enumerate(files[source]):
                        if moving == attacker:
                            word = files[source]
                            yield tuple(next_material), replace(files, (
                                (source, word[:index] + word[index + 1:]),
                                (target, target_word[:position] + (attacker,) + target_word[position + 1:])))


def check_witnesses():
    layer = {(8, 8, 8, 8): {((0, 1),) * 8}}
    for captures in (1, 2):
        following = defaultdict(set)
        for material, classes in layer.items():
            for files in classes:
                for next_material, next_files in capture_children(material, files):
                    following[next_material].add(next_files)
        layer = following
        for material, classes in layer.items():
            require(sum(material) == 32 - captures, "capture conservation")
            require(all(sum(material[2:]) - opposed(w) - captures <= 8 for w in classes),
                    "capture-class implies opposed-file condition")
    black_home = squares("a7 b7 c7 d7 e7 f7 g7 h7")
    fixtures = (
        ("capture_without_origins", (8, 8, 8, 6), squares("a2 b2 d2 e2 e3 f2 g2 h2"),
         squares("a7 b7 c7 f7 g7 h7"), (True, False, True)),
        ("origins_budget_without_capture", (7, 7, 8, 8), squares("b3 c3 d3 e3 f3 g3 h3 h2"),
         black_home, (True, True, False)),
        ("origins_without_budget", (8, 8, 8, 8), squares("a5 b5 c5 d5 e5 f5 g5 h5"),
         squares("a4 b4 c4 d4 e4 f4 g4 h4"), (False, True, False))
    )
    observations = {}
    for name, material, white, black, expected in fixtures:
        files = words(white, black)
        count = opposed(files)
        minimum = max(0, len(white) + len(black) - 8 - (32 - sum(material)))
        capture = files in layer.get(material, set()) if sum(material) == 30 else files == ((0, 1),) * 8
        actual = count >= minimum, origins(white, 0) and origins(black, 1), capture
        require(actual == expected, name)
        observations[name] = {"budget": actual[0], "origins": actual[1], "capture_class": actual[2],
                              "opposed_files": count, "required_opposed_files": minimum}
    return observations, layer


def read_origin_table(branch, exclusion):
    path = DATA / "mcdonagh_exclusion_tables" / f"{branch}-{exclusion}.txt"
    text = path.read_text()
    pin = PINS["CountChessPawnExclusions.hs"]
    branches = {"ordinary": "Ordinary", **{f"target-{i}": f"Target {i}" for i in range(4)}}
    exclusions = {"Unrestricted", "WhiteFailure", "BlackFailure", "BothFailures"}
    require(branch in branches and exclusion in exclusions, "known pawn table identity")
    # Parse the producer's fixed record format, including the conditioning
    # metadata. File names and symmetric final sums cannot establish identity.
    record = re.fullmatch(
        r'TableRecord \{recordSource = ("[^"\n]*"), recordBoard = ([0-9]+), '
        r'recordLimit = ([0-9]+), recordBranch = (Ordinary|Target [0-9]+), '
        r'recordExclusion = (Unrestricted|WhiteFailure|BlackFailure|BothFailures), '
        r'recordSeconds = [0-9]+(?:\.[0-9]+)?(?:[eE][+-]?[0-9]+)?, '
        r'recordTable = fromList (\[.*\])\}\s*', text)
    require(record is not None, "complete pawn table record")
    source, board, limit, encoded_branch, encoded_exclusion, entries = record.groups()
    require(literal_eval(source) == f"{pin}  CountChessPawnExclusions.hs\n", "pawn table source identity")
    require((int(board), int(limit), encoded_branch, encoded_exclusion)
            == (8, 8, branches[branch], exclusion), "pawn table conditioning identity")
    try:
        rows = literal_eval(entries)
    except (SyntaxError, ValueError) as error:
        raise AssertionError("literal pawn table entries") from error
    require(type(rows) is list, "pawn table entry list")
    table = {}
    for row in rows:
        require(type(row) is tuple and len(row) == 2, "pawn table key/value pair")
        key, value = row
        require(type(key) is tuple and len(key) == 3
                and all(type(x) is int for x in key), "integer pawn table coordinates")
        w, b, o = key
        require(0 <= w <= 8 and 0 <= b <= 8 and 0 <= o <= min(w, b),
                "pawn table coordinate domains")
        require(type(value) is int and value >= 0, "nonnegative integer table coefficient")
        require(key not in table, "unique pawn table coordinates")
        table[key] = value
    return table


def surviving_table(branch):
    tables = [read_origin_table(branch, x) for x in ("Unrestricted", "WhiteFailure", "BlackFailure", "BothFailures")]
    result = {key: sum(sign * table.get(key, 0) for sign, table in zip((1, -1, -1, 1), tables))
              for key in set().union(*tables)}
    require(all(value >= 0 for value in result.values()), "nonnegative origin intersection")
    return result


@cache
def inventories(size, rights):
    return tuple((int(rights == 0), q, r - rights, b, n)
                 for q, r, b, n in product(range(2), range(3), range(3), range(3))
                 if 1 + q + r + b + n == size and r >= rights)


@cache
def completion(i, j, empty, white_rights, black_rights):
    fixed = white_rights + int(white_rights > 0) + black_rights + int(black_rights > 0)
    available = 48 - empty - fixed
    total = 0
    polynomial = Fraction()
    for white in inventories(i, white_rights):
        for black in inventories(j, black_rights):
            remaining, ways, denominator = available, 1, 1
            for count in white + black:
                ways *= comb(remaining, count)
                remaining -= count
                denominator *= factorial(count)
            total += ways
            polynomial += Fraction(factorial(available), factorial(remaining) * denominator)
    require(polynomial == total, "binomial and falling-factorial inventory weights agree")
    return total


def weights(i, j, empty):
    plain = completion(i, j, empty, 0, 0)
    castling = sum(comb(2, a) * comb(2, b) * completion(i, j, empty, a, b)
                   for a, b in product(range(3), repeat=2))
    return plain, castling


@cache
def inventory_orders(pawns, rights):
    """Group final inventories by free men and visible minimum promotions.

    Each value orders those men on a selected set of squares. Original and
    promoted pieces of the same type are indistinguishable.
    """
    result = defaultdict(int)
    budget = 8 - pawns
    for q, r, b, n in product(range(2+budget), range(rights, 3+budget),
                              range(3+budget), range(3+budget)):
        promotions = max(0, q-1) + max(0, r-2) + max(0, b-2) + max(0, n-2)
        if promotions > budget or 1+q+r+b+n+pawns > 16:
            continue
        counts = (int(rights == 0), q, r-rights, b, n)
        free = remaining = sum(counts)
        orders = 1
        for count in counts:
            orders *= comb(remaining, count)
            remaining -= count
        result[(free, promotions)] += orders
    return dict(result)


def opposition_threshold(w, b, i, j, rho_w, rho_b, rights_w, rights_b):
    fixed_w = rights_w + int(rights_w > 0)
    fixed_b = rights_b + int(rights_b > 0)
    if w+rho_w > 8 or b+rho_b > 8 or w+i+fixed_w > 16 or b+j+fixed_b > 16:
        return None
    captures = 32 - w - b - i - j - fixed_w - fixed_b
    white_capacity = (8-b-rho_b) + captures-rho_w
    black_capacity = (8-w-rho_w) + captures-rho_b
    needed = max(0, w-white_capacity, b-black_capacity)
    return needed if needed <= min(w, b) else None


@cache
def general_weights(w, b, reserved):
    """Use integer binomial placements, independently of the rational kernel."""
    delta = [[0, 0] for _ in range(min(w, b)+1)]
    for rw, rb in product(range(3), repeat=2):
        free = 64-w-b-reserved-rw-int(rw > 0)-rb-int(rb > 0)
        masks = comb(2, rw) * comb(2, rb)
        for (i, rho_w), order_w in inventory_orders(w, rw).items():
            for (j, rho_b), order_b in inventory_orders(b, rb).items():
                needed = opposition_threshold(w, b, i, j, rho_w, rho_b, rw, rb)
                if needed is None or i+j > free:
                    continue
                ways = comb(free, i) * order_w * comb(free-i, j) * order_b
                delta[needed][1] += masks * ways
                if rw == rb == 0:
                    delta[needed][0] += ways
    result = []
    plain = castling = 0
    for d, c in delta:
        plain += d
        castling += c
        result.append((plain, castling))
    return tuple(result)


def check_general_weighting():
    text = (DATA / "budget_completion_weights.txt").read_text()
    rows = literal_eval(text)
    production = dict(rows)
    require(len(rows) == len(production), "unique production completion keys")
    expected = {(reserved, w, b, o): general_weights(w, b, reserved)[o]
                for reserved, branch in ((0, "ordinary"), (2, "ep"))
                for w, b, o in (read_origin_table("ordinary", "Unrestricted") if branch == "ordinary"
                               else set().union(*(read_origin_table(f"target-{f}", "Unrestricted")
                                                 for f in range(4))))}
    require(production == expected, "all production completion weights agree with independent binomial enumeration")
    totals = {}
    for mode in ("Unrestricted", "WhiteFailure", "BlackFailure", "BothFailures"):
        d = c = e = ce = 0
        for (w, b, o), number in read_origin_table("ordinary", mode).items():
            plain, castling = general_weights(w, b, 0)[o]
            d += number * plain
            c += number * castling
        for f in range(4):
            for (w, b, o), number in read_origin_table(f"target-{f}", mode).items():
                plain, castling = general_weights(w, b, 2)[o]
                e += 2 * number * plain
                ce += 2 * number * castling
        totals[mode] = (d, c, e, ce, 2*(c+ce))
    return totals, len(expected)


def record_tuple(text, label):
    matches = [line.removeprefix(label) for line in text.splitlines() if line.startswith(label)]
    require(len(matches) == 1, "unambiguous saved result")
    return literal_eval(matches[0])


def check_counts(layer):
    rows = [literal_eval(line) for line in (DATA / "gourion_symbolic16_14.txt").read_text().splitlines()[2:]]
    table = {material: (classes, raw, joint, ep) for material, classes, raw, joint, ep in rows}
    require(len(rows) == len(table) == 64 and set(table) == {(i, j, 8, 8) for i, j in product(range(1, 9), repeat=2)},
            "all 64 materials occur exactly once")
    for material, classes in layer.items():
        if material in table:
            raw = sum(product_count(comb(6, len(word)) for word in files) for files in classes)
            require(table[material][:2] == (len(classes), raw), "two-capture independent class enumeration")
    ordinary = surviving_table("ordinary")
    targets = [surviving_table(f"target-{file}") for file in range(4)]
    ep_table = {key: 2 * sum(t.get(key, 0) for t in targets) for key in set().union(*targets)}
    corrections = [0] * 5
    per_material = []
    for (i, j, _, _), (classes, raw, joint, ep) in sorted(table.items()):
        minimum = max(0, i + j - 8)
        old = sum(ordinary.get((8, 8, o), 0) for o in range(minimum, 9))
        old_ep = sum(ep_table.get((8, 8, o), 0) for o in range(minimum, 9))
        require(0 < joint <= raw and joint <= old and 0 < ep <= old_ep, "containment")
        require(table[(j, i, 8, 8)][:3] == (classes, raw, joint), "ordinary color symmetry")
        d, c = weights(i, j, 0)
        e, ce = weights(i, j, 2)
        delta = ((old - joint) * d, (old - joint) * c, (old_ep - ep) * e, (old_ep - ep) * ce)
        mirror_ep = table[(j, i, 8, 8)][3]
        enriched = 2 * delta[1] + delta[3] + (old_ep - mirror_ep) * ce
        per_material.append((i, j, *delta, enriched))
        for index, value in enumerate((*delta, enriched)):
            corrections[index] += value
    origin_text = (DATA / "mcdonagh_exclusion_bounds.txt").read_text()
    baseline = record_tuple(origin_text, "baseline: ")
    hall = record_tuple(origin_text, "Hall survivors: ")
    failures = [record_tuple(origin_text, label) for label in ("White failure: ", "Black failure: ", "both failures: ")]
    independently_weighted, completion_keys = check_general_weighting()
    require([independently_weighted[mode] for mode in
             ("Unrestricted", "WhiteFailure", "BlackFailure", "BothFailures")]
            == [baseline, *failures], "all twenty pawn tables independently weighted with promotions")
    require(tuple(a - b - c + d for a, b, c, d in zip(baseline, *failures)) == hall,
            "weighted origin inclusion-exclusion")
    revised = tuple(a - b for a, b in zip(hall, corrections))
    saved = record_tuple((DATA / "gourion_all16_safe_bounds.txt").read_text(),
                         "Gourion/Hall refined full bound with all sixteen-pawn materials: ")
    require(revised == saved, "all-material correction reproduces accepted count independently")
    require(revised[4] == 2 * (revised[1] + revised[3]), "global side-to-move sum")
    require(corrections[4] == 19170369936647887266299105455852056300, "strict capture refinement")
    current = json.loads((DATA / "joint_constraint_counts.json").read_text())
    fields = ("diagrams", "castling_diagrams", "canonical_ep", "castling_ep", "positions")
    require(current["schema"] == 1 and current["target"] == "ordinary_positions",
            "current report schema and target")
    require(tuple(current["budget"][field] for field in fields) == baseline,
            "current budget computation matches frozen baseline")
    require(tuple(current["budget_origins"][field] for field in fields) == hall,
            "current origin computation matches frozen baseline")
    require(tuple(current["joint"][field] for field in fields) == revised,
            "direct guarded sum agrees with independent historical subtraction")
    require(all(current["outside_capture_domain"][field] + current["inside_capture_domain"][field]
                == current["joint"][field] for field in fields), "disjoint guarded-domain sum")
    return {"baseline": baseline, "origin_intersection": hall, "capture_correction": corrections,
            "joint": revised, "material_count": len(table), "per_material_corrections": per_material,
            "inventory_weights_checked": completion.cache_info().currsize,
            "promotion_completion_keys_checked": completion_keys,
            "independent_promoted_inventory_aggregates": independently_weighted}


def product_count(values):
    result = 1
    for value in values:
        result *= value
    return result


def choose(n, k):
    return comb(n, k) if 0 <= k <= n else 0


def bishop_placements(light, dark, white, black):
    return sum(choose(light, w) * choose(dark, white-w)
               * choose(light-w, b) * choose(dark-white+w, black-b)
               for w, b in product(range(2), repeat=2)
               if 0 <= white-w <= 1 and 0 <= black-b <= 1)


@cache
def non_bishop_placements(free, i, j, kw, kb, white_bishops, black_bishops):
    """Choose squares by piece type, without the production polynomials."""
    total = 0
    for white in inventories(i, kw):
        if white[3] != white_bishops:
            continue
        for black in inventories(j, kb):
            if black[3] != black_bishops:
                continue
            remaining, ways = free, 1
            for count in white[:3] + white[4:] + black[:3] + black[4:]:
                ways *= choose(remaining, count)
                remaining -= count
            total += ways
    return total


def check_square_color_counts():
    """Reconcile both completion policies by material, rights, and bishops.

    Input histogram generation is not repeated. Black-double-step counts use
    color/rank reversal; per-material position totals do not double White's
    target count, which is symmetric only after summing all materials.
    """
    rows = [literal_eval(line) for line in
            (DATA / "gourion_square_colors16_14.txt").read_text().splitlines()[2:]]
    colors = {material: bins for material, bins in rows}
    materials = {(i, j, 8, 8) for i, j in product(range(1, 9), repeat=2)}
    require(len(rows) == len(colors) == 64 and set(colors) == materials,
            "complete color material table")
    scalar = {material: (joint, ep) for material, _, _, joint, ep in
              (literal_eval(line) for line in
               (DATA / "gourion_symbolic16_14.txt").read_text().splitlines()[2:])}
    for material, bins in colors.items():
        require(len(bins) == 17 and [row[0] for row in bins] == list(range(17))
                and all(type(n) is int and n >= 0 for row in bins for n in row),
                "color bins are ordered, complete, and nonnegative")
        require(tuple(sum(row[k] for row in bins) for k in (1, 2)) == scalar[material],
                "both scalar marginals")
    totals = [defaultdict(int), defaultdict(int)]
    branches = []
    for i, j, _, _ in sorted(materials):
        bins = colors[(i, j, 8, 8)]
        reversed_bins = colors[(j, i, 8, 8)]
        for mw, mb, wb, bb in product(range(4), range(4), range(3), range(3)):
            kw, kb = mw.bit_count(), mb.bit_count()
            fixed_light = bool(mw & 2) + bool(mb) + bool(mb & 1)
            fixed_dark = bool(mw) + bool(mw & 1) + bool(mb & 2)
            values = [defaultdict(int), defaultdict(int)]
            for empty in (0, 2):
                free = 48-empty-fixed_light-fixed_dark
                non_bishops = non_bishop_placements(free-wb-bb, i, j, kw, kb, wb, bb)
                if not non_bishops:
                    continue
                unrestricted = choose(free, wb) * choose(free-wb, bb) * non_bishops
                for light, ordinary, white_ep in bins:
                    available_light = 32-light-empty//2-fixed_light
                    available_dark = 32-(16-light)-empty//2-fixed_dark
                    restricted = bishop_placements(available_light, available_dark, wb, bb) * non_bishops
                    require(0 <= restricted <= unrestricted, "color completion containment")
                    for value, weight in zip(values, (unrestricted, restricted)):
                        if empty == 0:
                            value["noep"] += ordinary * weight
                        else:
                            value["white_ep"] += white_ep * weight
                            value["black_ep"] += reversed_bins[16-light][2] * weight
            for value, total in zip(values, totals):
                value["positions"] = 2*value["noep"] + value["white_ep"] + value["black_ep"]
                total["castling_diagrams"] += value["noep"]
                total["castling_ep"] += value["white_ep"]
                total["black_ep"] += value["black_ep"]
                total["positions"] += value["positions"]
                if mw == mb == 0:
                    total["diagrams"] += value["noep"]
                    total["canonical_ep"] += value["white_ep"]
            if values[0]["positions"]:
                branches.append({"material": [i, j, 8, 8], "rights_bits": [mw, mb],
                                 "bishops": [wb, bb], "unrestricted": dict(values[0]),
                                 "square_color": dict(values[1]),
                                 "removed_positions": values[0]["positions"]-values[1]["positions"]})
    results = []
    for total, filename in zip(totals, ("joint_constraint_counts.json", "joint_square_color_counts.json")):
        require(total.pop("black_ep") == total["castling_ep"], "global EP color symmetry")
        result = json.loads((DATA / filename).read_text())
        require(dict(total) == result["inside_capture_domain"], "independent color branch completion")
        require(all(total[field]+result["outside_capture_domain"][field] == result["joint"][field]
                    for field in total), "independent color joint sum")
        results.append(result)
    require(results[0]["outside_capture_domain"] == results[1]["outside_capture_domain"],
            "unchanged outside branch")
    removed = totals[0]["positions"]-totals[1]["positions"]
    require(removed == 117112672085355769773212942239515780
            and sum(row["removed_positions"] for row in branches) == removed,
            "branch-level reduction reconciles with the reported decrement")
    return {"small_square_cases": check_bishop_placements(), "histogram_bins": 64*17,
            "unrestricted": dict(totals[0]), "square_color": dict(totals[1]),
            "removed_positions": removed, "branches": branches,
            "rights_encoding": "bit 0: a-file rook; bit 1: h-file rook; nonempty fixes king",
            "position_identity": "2*noep + white_ep + black_ep for each branch"}


def check_bishop_placements():
    """Compare the color formula with independent disjoint-square enumeration."""
    cases = 0
    for free in range(7):
        squares = tuple(range(free))
        for light, white, black in product(range(free + 1), range(3), range(3)):
            expected = sum(
                1 for ws in combinations(squares, white)
                for bs in combinations(tuple(s for s in squares if s not in ws), black)
                if (white != 2 or sum(s < light for s in ws) == 1)
                and (black != 2 or sum(s < light for s in bs) == 1))
            require(bishop_placements(light, free-light, white, black) == expected,
                    "bishop-color formula agrees with square subsets")
            cases += 1
    return cases


def verify():
    inputs = [ROOT / path for path in PINS] + sorted((DATA / "mcdonagh_exclusion_tables").glob("*.txt"))
    inputs.append(Path(__file__))
    inputs.append(DATA / "budget_completion_weights.txt")
    inputs.extend((ROOT / "SOURCES.sha256", DATA / "joint_constraint_counts.json",
                   DATA / "joint_square_color_counts.json", DATA / "gourion_square_colors16_14.txt"))
    source_pins = {}
    for line in (ROOT / "SOURCES.sha256").read_text().splitlines():
        pin, name = line.split()
        require(len(pin) == 64 and Path(name).name == name and name not in source_pins,
                "unambiguous source manifest")
        source_pins[name] = pin
        inputs.append(ROOT / name)
    require({"CountChessDirect.hs", "CountChessJoint.hs", "CountChessJointTest.hs",
             "verify_constraint_systems.py"} <= source_pins.keys(), "current sources are pinned")
    before = {str(path.relative_to(ROOT)): digest(path) for path in inputs}
    require(all(before[path] == pin for path, pin in PINS.items()), "pinned sources and results")
    require(all(before[path] == pin for path, pin in source_pins.items()), "current source identities")
    graph_cases = check_systems()
    pure_relaxations = check_pure_relaxations()
    conditional_cases = check_conditional_joins()
    witnesses, layer = check_witnesses()
    counts = check_counts(layer)
    square_colors = check_square_color_counts()
    require(before == {str(path.relative_to(ROOT)): digest(path) for path in inputs}, "inputs unchanged during audit")
    return {"status": "passed", "observed_at": datetime.now(timezone.utc).isoformat(),
            "scope": "Finite counterexamples and independent promotion-aware weighting of all twenty origin tables and 64 capture rows; no full pawn regeneration or Lean replay.",
            "endpoint_realization_cases": graph_cases, "conditional_join_cases": conditional_cases,
            "pure_relaxations": pure_relaxations,
            "witnesses": witnesses,
            "counts": counts, "square_colors": square_colors,
            "source_provenance": source_provenance(source_pins), "sha256": before}


if __name__ == "__main__":
    report = verify()
    destination = DATA / "constraint_systems_verification.json"
    destination.write_text(json.dumps(report, indent=2) + "\n")
    print(json.dumps({"status": report["status"], "materials": report["counts"]["material_count"],
                      "joint_position_count": report["counts"]["joint"][4], "report": str(destination)}, indent=2))
