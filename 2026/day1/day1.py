from pathlib import Path
from collections import Counter
import math


def part1(input):
    counts = Counter(input)
    return math.prod(i for i, _ in counts.most_common()[:3])


def part2(input):
    counts = Counter(input)
    return math.prod(i for i, _ in counts.most_common()[-3:])

if __name__ == "__main__":
    inputPath = Path(__file__).parent.resolve() / "input.txt"
    input = Path(inputPath).read_text().strip()

    # input = """
    # 57
    # 57
    # 55
    # 57
    # 76
    # 78
    # 57
    # 45
    # 43
    # 78
    # 43
    # 76
    # 43
    # 78
    # 57
    # 45
    # 57
    # 76
    # 43
    # 43
    # 76
    # """.strip()

    parsedInput = list(map(int, input.split("\n")))

    print(f"Part 1: {part1(parsedInput)}")
    print(f"Part 2: {part2(parsedInput)}")
