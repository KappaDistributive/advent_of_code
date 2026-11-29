import heapq
from pathlib import Path

Point = tuple[int, int]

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

    def neighbors(self, pos: Point) -> list[Point]:
        result: list[Point] = []
        x, y = pos
        for o_x, o_y in OFFSETS:
            if self.at((x + o_x, y + o_y)) == ".":
                result.append((x + o_x, y + o_y))
        for _, s, d in self.portals:
            if s == (x, y):
                result.append(d)
            if d == (x, y):
                result.append(s)
        return result

    def dijkstra(self, start: Point) -> dict[Point, int]:
        dist = {start: 0}
        pq = [(0, start)]
        while pq:
            d, u = heapq.heappop(pq)
            if d > dist[u]:
                continue
            for v in self.neighbors(u):
                nd = d + 1
                if nd < dist.get(v, 1e100):
                    dist[v] = nd
                    heapq.heappush(pq, (nd, v))
        return dist


def part_one(map: Map) -> int:
    return map.dijkstra(map.start)[map.destination]


def part_two() -> str:
    return "2"


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2019/input_20.txt"
    with open(path, "r") as f:
        data = f.read()
    map = Map(data)

    print(f"Part One: {part_one(map)}")
    print(f"Part Two: {part_two()}")
