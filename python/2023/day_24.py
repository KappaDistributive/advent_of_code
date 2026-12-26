from pathlib import Path

import numpy as np


def cross2(a: np.ndarray, b: np.ndarray) -> float:
    return a[0] * b[1] - a[1] * b[0]


class Hailstone:

    def __init__(self, data: str):
        splits = data.replace("  ", " ").split(" ")
        self.x = float(splits[0].removesuffix(","))
        self.y = float(splits[1].removesuffix(","))
        self.z = float(splits[2])
        self.d_x = float(splits[4].removesuffix(","))
        self.d_y = float(splits[5].removesuffix(","))
        self.d_z = float(splits[6])

    def to_numpy(self, part_one: bool = True) -> tuple[np.ndarray, np.ndarray]:
        if part_one:
            return np.asarray((self.x, self.y), dtype=float), np.asarray(
                (self.d_x, self.d_y), dtype=float
            )
        return np.asarray((self.x, self.y, self.z), dtype=float), np.asarray(
            (self.d_x, self.d_y, self.d_z), dtype=float
        )

    def intersect2d(
        self, other: "Hailstone", tol: float = 1e-9
    ) -> tuple[np.ndarray, float, float] | None:
        p1, d1 = self.to_numpy(part_one=True)
        p2, d2 = other.to_numpy(part_one=True)

        denom = cross2(d1, d2)
        if abs(denom) <= tol * np.linalg.norm(d1) * np.linalg.norm(d2):
            return None  # parallel or the same line

        w = p2 - p1
        t = cross2(w, d2) / denom
        s = cross2(w, d1) / denom
        return p1 + t * d1, t, s

    def intersect3d(
        self, other: "Hailstone", tol: float = 1e-9
    ) -> tuple[np.ndarray | None, float]:
        """
        Returns (point, gap):
          point: the intersection, or None if the lines are skew or parallel
          gap:   shortest distance between the lines
        """
        p1, d1 = self.to_numpy(part_one=False)
        p2, d2 = other.to_numpy(part_one=False)
        d1 = d1 / np.linalg.norm(d1)
        d2 = d2 / np.linalg.norm(d2)

        w = p2 - p1
        n = np.cross(d1, d2)
        n2 = n @ n  # sin^2 of the angle between the lines

        if n2 < 1e-12:  # parallel or the same line
            return None, np.linalg.norm(np.cross(w, d1))

        t = np.cross(w, d2) @ n / n2
        s = np.cross(w, d1) @ n / n2

        q1 = p1 + t * d1  # closest point on line 1
        q2 = p2 + s * d2  # closest point on line 2
        gap = np.linalg.norm(q1 - q2)

        return ((q1 + q2) / 2 if gap <= tol else None), gap

    def __str__(self) -> str:
        return (
            f"{self.x:.0f}, {self.y:.0f}, {self.z:.0f} @ "
            f"{self.d_x:.0f}, {self.d_y:.0f}, {self.d_z:.0f}"
        )


def part_one(data: list[str]):
    hailstones = [Hailstone(line) for line in data]
    l = len(hailstones)
    result = 0
    lower, upper = 200000000000000, 400000000000000
    for i in range(l):
        for j in range(i + 1, l):
            intersection = hailstones[i].intersect2d(hailstones[j])
            if intersection is not None:
                point = intersection[0]
                if (
                    intersection[1] >= 0
                    and intersection[2] >= 0
                    and lower <= point[0] <= upper
                    and lower <= point[1] <= upper
                ):
                    result += 1
    return result


def part_two(): ...


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_24.txt"
    with open(path, "r") as f:
        data = f.read().splitlines()
    print(f"Part one: {part_one(data)}")
    print(f"Part one: {part_two()}")
