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


CONNECTIONS: dict[str, tuple[int, ...]] = {
    # directions: 0 = up, 1 = right, 2 = down, 3 = left
    "|": (0, 2),
    "-": (1, 3),
    "F": (1, 2),
    "7": (2, 3),
    "L": (0, 1),
    "J": (0, 3),
}
DELTAS: tuple[tuple[int, int], ...] = ((0, -1), (1, 0), (0, 1), (-1, 0))
UNKNOWN, OFF, ON = -1, 0, 1


class Contradiction(Exception):
    pass


class LoopSolver:
    """Finds a single closed loop through every non-obstruction tile.

    Each edge between two adjacent tiles is either ON, OFF or UNKNOWN. Every trace tile
    needs exactly two ON edges, and ON edges must never close a loop early.
    """

    def __init__(self, data: str):
        lines = data.splitlines()
        self.height = len(lines)
        self.width = len(lines[0])
        self.grid = lines
        self.cells: list[tuple[int, int]] = [
            (x, y)
            for y in range(self.height)
            for x in range(self.width)
            if lines[y][x] != "#"
        ]
        self.index: dict[tuple[int, int], int] = {
            cell: i for i, cell in enumerate(self.cells)
        }
        # neighbours[cell][direction] = (edge, other cell) or None
        self.neighbours: list[list[tuple[int, int] | None]] = [
            [None] * 4 for _ in self.cells
        ]
        self.edge_cells: list[tuple[int, int]] = []
        for i, (x, y) in enumerate(self.cells):
            for direction in (1, 2):
                dx, dy = DELTAS[direction]
                j = self.index.get((x + dx, y + dy))
                if j is None:
                    continue
                edge = len(self.edge_cells)
                self.edge_cells.append((i, j))
                self.neighbours[i][direction] = (edge, j)
                self.neighbours[j][(direction + 2) % 4] = (edge, i)
        self.edges: list[int] = [UNKNOWN] * len(self.edge_cells)
        # For a path endpoint: the other endpoint of its path.
        self.end: list[int] = list(range(len(self.cells)))
        self.degree: list[int] = [0] * len(self.cells)
        self.on_count = 0
        self.closed = False
        self.queue: list[int] = []

    def set_edge(self, edge: int, value: int):
        current = self.edges[edge]
        if current == value:
            return
        if current != UNKNOWN:
            raise Contradiction
        a, b = self.edge_cells[edge]
        self.edges[edge] = value
        if value == ON:
            if self.closed:
                raise Contradiction
            ea, eb = self.end[a], self.end[b]
            self.degree[a] += 1
            self.degree[b] += 1
            self.on_count += 1
            if ea == b:
                # Closing a loop is only fine if it covers every tile.
                if self.on_count != len(self.cells):
                    raise Contradiction
                self.closed = True
            else:
                self.end[ea], self.end[eb] = eb, ea
                self.forbid_closing(ea, eb)
        self.queue.append(a)
        self.queue.append(b)

    def forbid_closing(self, a: int, b: int):
        if self.on_count == len(self.cells) - 1:
            return
        for neighbour in self.neighbours[a]:
            if neighbour is not None and neighbour[1] == b \
                and self.edges[neighbour[0]] == UNKNOWN:
                    self.set_edge(neighbour[0], OFF)

    def propagate(self):
        while self.queue:
            cell = self.queue.pop()
            edges = [n[0] for n in self.neighbours[cell] if n is not None]
            on = sum(1 for e in edges if self.edges[e] == ON)
            unknown = [e for e in edges if self.edges[e] == UNKNOWN]
            if on > 2 or on + len(unknown) < 2:
                raise Contradiction
            if not unknown:
                continue
            if on == 2:
                for e in unknown:
                    self.set_edge(e, OFF)
            elif on + len(unknown) == 2:
                for e in unknown:
                    self.set_edge(e, ON)

    def snapshot(self):
        return (
            self.edges[:],
            self.end[:],
            self.degree[:],
            self.on_count,
            self.closed,
        )

    def restore(self, state):
        edges, end, degree, on_count, closed = state
        self.edges, self.end, self.degree = edges[:], end[:], degree[:]
        self.on_count, self.closed = on_count, closed
        self.queue = []

    def choose_edge(self) -> int | None:
        # Branch on an unknown edge of the most constrained tile.
        best, best_score = None, None
        for cell in range(len(self.cells)):
            if self.degree[cell] == 2:
                continue
            unknown = [
                n[0]
                for n in self.neighbours[cell]
                if n is not None and self.edges[n[0]] == UNKNOWN
            ]
            if not unknown:
                continue
            score = (len(unknown), -self.degree[cell])
            if best_score is None or score < best_score:
                best, best_score = unknown[0], score
                if score == (2, -1):
                    break
        return best

    def solve(self) -> bool:
        for i, (x, y) in enumerate(self.cells):
            self.queue.append(i)
            symbol = self.grid[y][x]
            if symbol in CONNECTIONS:
                for direction in range(4):
                    neighbour = self.neighbours[i][direction]
                    wanted = ON if direction in CONNECTIONS[symbol] else OFF
                    if neighbour is None:
                        if wanted == ON:
                            raise Contradiction
                    else:
                        self.set_edge(neighbour[0], wanted)
        self.propagate()
        return self.search()

    def search(self) -> bool:
        edge = self.choose_edge()
        if edge is None:
            return self.closed
        state = self.snapshot()
        for value in (ON, OFF):
            try:
                self.set_edge(edge, value)
                self.propagate()
                if self.search():
                    return True
            except Contradiction:
                pass
            self.restore(state)
        return False

    def board(self) -> str:
        rows = [list(line) for line in self.grid]
        for i, (x, y) in enumerate(self.cells):
            directions = tuple(
                d
                for d in range(4)
                if self.neighbours[i][d] is not None
                and self.edges[self.neighbours[i][d][0]] == ON
            )
            rows[y][x] = next(s for s, c in CONNECTIONS.items() if c == directions)
        return "\n".join("".join(row) for row in rows) + "\n"


def part_two(data: str) -> int:
    solver = LoopSolver(data)
    assert solver.solve(), "No single loop found"
    return Tile(solver.board()).score()


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2026/input_09.txt"
    with open(path, "r") as f:
        data = f.read()

    print(f"Part One: {part_one(data)}")
    print(f"Part Two: {part_two(data)}")
