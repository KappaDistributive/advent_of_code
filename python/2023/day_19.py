from pathlib import Path


def numbers(data: str) -> list[int]:
    result: list[int] = []
    value: int = 0
    in_number: bool = False
    for d in data:
        if "0" <= d <= "9":
            in_number = True
            value *= 10
            value += int(d) - int("0")
        elif in_number:
            result.append(value)
            value = 0
            in_number = False
    return result


class Part:
    def __init__(self, data: str):
        values = numbers(data)
        assert len(values) == 4
        self.x: int = values[0]
        self.m: int = values[1]
        self.a: int = values[2]
        self.s: int = values[3]

    def __getitem__(self, key: str) -> int:
        match key:
            case "x":
                return self.x
            case "m":
                return self.m
            case "a":
                return self.a
            case "s":
                return self.s
            case _:
                raise RuntimeError(f"Received invalid key: {key!r}")

    def __str__(self) -> str:
        return f"{{x={self.x},m={self.m},a={self.a},s={self.s}}}"

    def __repr__(self) -> str:
        return self.__str__()

    def value(self) -> int:
        return self.x + self.m + self.a + self.s


class Compare:
    def __init__(self, data: str):
        self.trivial = not ":" in data
        self.greater = ">" in data
        self.value = -1 if self.trivial else numbers(data)[0]
        self.variable = data.split(">" if self.greater else "<")[0]

    def __call__(self, part: Part) -> bool:
        if self.trivial:
            return True
        elif self.greater:
            return part[self.variable] > self.value
        return part[self.variable] < self.value

    def __str__(self) -> str:
        if self.trivial:
            return "TRUE"
        return f"{self.variable}{'>' if self.greater else '<'}{self.value}"

    def __repr__(self) -> str:
        return self.__str__()


Workflow = list[tuple[Compare, str]]


def name(data: str) -> str:
    return data.split("{")[0]


def workflow(data: str) -> Workflow:
    entries = data.split("{")[1][:-1].split(",")
    result: Workflow = []
    for entry in entries:
        name: str = ""
        if ":" in entry:
            name = entry.split(":")[1]
        else:
            name = entry
        result.append((Compare(entry), name))
    return result


def prepare(data: str) -> tuple[dict[str, Workflow], list[Part]]:
    workflows: dict[str, Workflow] = {}
    parts: list[Part] = []
    in_workflows: bool = True
    for row in data.split("\n"):
        if not row.strip():
            in_workflows = False
            continue
        if in_workflows:
            workflows[name(row)] = workflow(row)
        else:
            parts.append(Part(row))
    return workflows, parts


def process(part: Part, workflows: dict[str, Workflow], label: str = "in") -> bool:
    if label == "A":
        return True
    if label == "R":
        return False
    wf = workflows[label]
    for c, l in wf:
        if c(part):
            return process(part, workflows, l)


def part_one(workflows: dict[str, Workflow], parts: list[Part]) -> int:
    result: int = 0
    for part in parts:
        if process(part, workflows):
            result += part.value()
    return result


def part_two(data: str) -> int:
    return 0


if __name__ == "__main__":
    path = Path(__file__).parent.parent.parent / "data/2023/input_19.txt"
    with open(path, "r") as f:
        workflows, parts = prepare(f.read())

    print(f"Part One: {part_one(workflows, parts)}")
