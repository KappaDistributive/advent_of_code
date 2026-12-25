from collections import Counter
from pathlib import Path

CARD_ORDER = "23456789TJQKA"


def hand_key(hand: str) -> tuple[list[int], list[int]]:
    # Sorted group sizes rank hand types correctly:
    # [5] > [4,1] > [3,2] > [3,1,1] > [2,2,1] > [2,1,1,1] > [1,1,1,1,1]
    hand_type = sorted(Counter(hand).values(), reverse=True)
    return hand_type, [CARD_ORDER.index(card) for card in hand]


def part_one(lines: list[str]) -> int:
    hands = [(hand, int(bid)) for hand, bid in (line.split() for line in lines)]
    hands.sort(key=lambda h: hand_key(h[0]))
    return sum(rank * bid for rank, (_, bid) in enumerate(hands, start=1))


def part_two(lines: list[str]) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_07.txt"
    lines = path.read_text().strip().splitlines()
    print(f"Part one: {part_one(lines)}")
    print(f"Part two: {part_two(lines)}")
