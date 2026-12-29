"""Build a blind queue and score paired human decisions only after lock."""

import random


def schedule(count, percent, seed):
    rng = random.Random(f"studio-v1:{seed}")
    if count < 2:
        return list(range(count))
    gap = min(10, count // 2)
    repeats = max(1, (count * percent + 50) // 100) if percent else 0
    # Spread repeat positions over the available queue. Never repeat a repeat.
    insertions = {}
    eligible = []
    first_unused = 0
    for n in range(repeats):
        start = gap + 1 + n * (count - gap) // repeats
        end = gap + (n + 1) * (count - gap) // repeats
        position = rng.randint(start, end)
        eligible.extend(range(first_unused, position - gap))
        first_unused = position - gap
        index = rng.randrange(len(eligible))
        insertions[position] = eligible[index]
        eligible[index] = eligible[-1]
        eligible.pop()
    order = []
    for i in range(count):
        order.append(i)
        if i + 1 in insertions:
            order.append(insertions[i + 1])
    return order


def agreement(order, answers):
    first = {}
    cells = {"00": 0, "01": 0, "10": 0, "11": 0}
    for key, answer in zip(order, answers, strict=True):
        if key in first:
            cells[first[key] + answer["value"]] += 1
        else:
            first[key] = answer["value"]
    n = sum(cells.values())
    if not n:
        return {"pairs": 0}
    yes1, yes2 = cells["11"] + cells["10"], cells["11"] + cells["01"]
    expected = (yes1 * yes2 + (n - yes1) * (n - yes2)) / n**2
    observed = (cells["00"] + cells["11"]) / n
    return dict(pairs=n, cells=cells, observed=observed,
                kappa=None if expected == 1 else (observed - expected) / (1 - expected))
