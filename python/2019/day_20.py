import heapq
from pathlib import Path

Point = tuple[int, int]

# (position, recursion level)
State = tuple[Point, int]

OFFSETS: list[Point] = [(0, -1), (1, 0), (0, 1), (-1, 0)]


class Map:

    def __init__(self, data: str):
        self.data: list[str] = data.splitlines()
        self.width: int = len(self.data[0])
        self.height: int = len(self.data)
        init_data = self._init()

        # self.portals is a dict that maps
        #   label -> (position_1, position_2)
        # with position_1 and position_2 being the Points connected
        # on this map in no particular order
        self.portals: list[tuple[str, Point, Point]] = init_data[0]

        self.start: Point = init_data[1]
        self.destination: Point = init_data[2]

    def _init(self) -> tuple[list[tuple[str, Point, Point]], Point, Point]:
        scratch: dict[str, list[Point]] = {}
        for o_x, o_y in OFFSETS:
            for y in range(self.height):
                for x in range(self.width):
                    label = self.at((x, y)) + self.at((x + o_x, y + o_y))
                    if o_x < 0 or o_y < 0:
                        label = label[::-1]
                    if all("A" <= x <= "Z" for x in label):
                        assert self.at((x + 2 * o_x, y + 2 * o_y)) in (" ", ".")
                        if self.at((x + 2 * o_x, y + 2 * o_y)) == " ":
                            continue
                        if label not in scratch:
                            scratch[label] = []
                        scratch[label].append((x + 2 * o_x, y + 2 * o_y))

        result: list[tuple[str, Point, Point]] = []
        for label, positions in scratch.items():
            assert label in ("AA", "ZZ") or len(positions) == 2
            if label in ("AA", "ZZ"):
                continue
            result.append((label, positions[0], positions[1]))

        assert len(scratch["AA"]) == 1 and len(scratch["ZZ"]) == 1
        return result, scratch["AA"][0], scratch["ZZ"][0]

    def at(self, pos: Point) -> str:
        if pos[0] < 0 or pos[0] >= self.width or pos[1] < 0 or pos[1] >= self.height:
            return " "
        return self.data[pos[1]][pos[0]]

    def is_outer(self, pos: Point) -> bool:
        x, y = pos
        return x == 2 or y == 2 or x == self.width - 3 or y == self.height - 3

    def neighbors(self, state: State, recursive: bool = False) -> list[State]:
        result: list[State] = []
        (x, y), level = state
        for o_x, o_y in OFFSETS:
            if self.at((x + o_x, y + o_y)) == ".":
                result.append(((x + o_x, y + o_y), level))
        for _, s, d in self.portals:
            for here, there in ((s, d), (d, s)):
                if here != (x, y):
                    continue
                if not recursive:
                    result.append((there, level))
                elif not self.is_outer(here):
                    if level < len(self.portals):
                        result.append((there, level + 1))
                elif level > 0:
                    result.append((there, level - 1))
        return result

    def dijkstra(
        self, start: State, target: State | None = None, recursive: bool = False
    ) -> dict[State, int]:
        dist = {start: 0}
        pq = [(0, start)]
        while pq:
            d, u = heapq.heappop(pq)
            if d > dist[u]:
                continue
            if u == target:
                break
            for v in self.neighbors(u, recursive):
                nd = d + 1
                if nd < dist.get(v, 1e100):
                    dist[v] = nd
                    heapq.heappush(pq, (nd, v))
        return dist


def part_one(map: Map) -> int:
    start, destination = (map.start, 0), (map.destination, 0)
    return map.dijkstra(start, destination)[destination]


def part_two(map: Map) -> int:
    start, destination = (map.start, 0), (map.destination, 0)
    return map.dijkstra(start, destination, recursive=True)[destination]


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2019/input_20.txt"
    with open(path, "r") as f:
        data = f.read()
    map = Map(data)

    print(f"Part One: {part_one(map)}")
    print(f"Part Two: {part_two(map)}")
