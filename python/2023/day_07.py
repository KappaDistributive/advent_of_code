from collections import Counter
from pathlib import Path

CARD_ORDER = "23456789TJQKA"
JOKER_CARD_ORDER = "J23456789TQKA"


def hand_key(hand: str, jokers: bool = False) -> tuple[list[int], list[int]]:
    # Sorted group sizes rank hand types correctly:
    # [5] > [4,1] > [3,2] > [3,1,1] > [2,2,1] > [2,1,1,1] > [1,1,1,1,1]
    counts = Counter(hand)
    num_jokers = counts.pop("J", 0) if jokers else 0
    hand_type = sorted(counts.values(), reverse=True) or [0]
    # Jokers are always best spent joining the largest group.
    hand_type[0] += num_jokers

    order = JOKER_CARD_ORDER if jokers else CARD_ORDER
    return hand_type, [order.index(card) for card in hand]


def total_winnings(lines: list[str], jokers: bool = False) -> int:
    hands = [(hand, int(bid)) for hand, bid in (line.split() for line in lines)]
    hands.sort(key=lambda h: hand_key(h[0], jokers))
    return sum(rank * bid for rank, (_, bid) in enumerate(hands, start=1))


def part_one(lines: list[str]) -> int:
    return total_winnings(lines)


def part_two(lines: list[str]) -> int:
    return total_winnings(lines, jokers=True)


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_07.txt"
    lines = path.read_text().strip().splitlines()
    print(f"Part one: {part_one(lines)}")
    print(f"Part two: {part_two(lines)}")
