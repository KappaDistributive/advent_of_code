from pathlib import Path

SYMBOLS: set[str] = {".", "#", "|", "-", "F", "7", "L", "J"}


class Tile:
    def __init__(self, data: str):
        self.data: dict[tuple[int, int], str] = {}
        self.additions: dict[tuple[int, int], str] = {}
        lines = data.splitlines()
        self.height = len(lines)

        for y, line in enumerate(lines):
            self.width = len(line)
            for x in range(len(line)):
                self.data[(x, y)] = line[x]

    def __str__(self) -> str:
        buffer: list[str] = []
        for y in range(self.height):
            for x in range(self.width):
                buffer.append(self.at(x, y))
            buffer.append("\n")
        return "".join(buffer)

    def at(self, x: int, y: int) -> str:
        if 0 <= x < self.width and 0 <= y < self.height:
            if (x, y) in self.additions:
                return self.additions[(x, y)]
            return self.data[(x, y)]
        return "#"

    def insert(self, x: int, y: int, symbol: str):
        assert symbol in SYMBOLS
        assert 0 <= x < self.width
        assert 0 <= y < self.height
        assert self.at(x, y) == "."
        self.additions[(x, y)] = symbol

    def candidates(self, x: int, y: int) -> set[str]:
        if self.at(x, y) != ".":
            return set()
        # SYMBOLS: set[str] = {".", "#", "|", "-", "F", "7", "L", "J"}
        if self.at(x - 1, y) in "-FL":
            if self.at(x + 1, y) in "-7J":
                return {"-"}
            if self.at(x, y - 1) in "|F7":
                return {"J"}
            if self.at(x, y + 1) in "|LJ":
                return {"7"}
        if self.at(x + 1, y) in "-7J":
            if self.at(x - 1, y) in "-FL":
                return {"-"}
            if self.at(x, y - 1) in "|F7":
                return {"L"}
            if self.at(x, y + 1) in "|LJ":
                return {"F"}
        if self.at(x, y - 1) in "|F7":
            if self.at(x, y + 1) in "|LJ":
                return {"|"}
            if self.at(x - 1, y) in "-FL":
                return {"J"}
            if self.at(x + 1, y) in "-7J":
                return {"L"}
        if self.at(x, y + 1) in "|LJ":
            if self.at(x, y - 1) in "|F7":
                return {"|"}
            if self.at(x - 1, y) in "-FL":
                return {"7"}
            if self.at(x + 1, y) in "-7J":
                return {"F"}
        illegal: set[str] = {".", "#"}
        if self.at(x, y - 1) in "#-LJ":
            illegal.add("|")
            illegal.add("L")
            illegal.add("J")
        if self.at(x, y + 1) in "#-F7":
            illegal.add("|")
            illegal.add("7")
            illegal.add("F")
        if self.at(x - 1, y) in "#|7J":
            illegal.add("-")
            illegal.add("7")
            illegal.add("J")
        if self.at(x + 1, y) in "#|FL":
            illegal.add("-")
            illegal.add("F")
            illegal.add("L")
        candidates: set[str] = set()
        for symbol in SYMBOLS:
            if symbol not in illegal:
                candidates.add(symbol)
        return candidates

    def symbol_score(self, symbol: str) -> int:
        match symbol:
            case "|":
                return 2
            case "-":
                return 3
            case "F":
                return 5
            case "7":
                return 7
            case "L":
                return 11
            case "J":
                return 13
            case _:
                return 0

    def position_factor(self, x: int, y: int) -> int:
        return 1 + y + x * 1000

    def score(self) -> int:
        result: int = 0
        for y in range(self.height):
            for x in range(self.width):
                result += self.position_factor(x, y) * self.symbol_score(self.at(x, y))
        return result


def part_one(data: str) -> int:
    tile = Tile(data)
    update: bool = True
    while update:
        update = False
        for y in range(tile.height):
            for x in range(tile.width):
                candidates = tile.candidates(x, y)
                if len(candidates) == 1:
                    update = True
                    symbol = candidates.pop()
                    tile.insert(x, y, symbol)
    return tile.score()


def part_two(_: str) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_09.txt"
    with open(path, "r") as f:
        data = f.read()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
