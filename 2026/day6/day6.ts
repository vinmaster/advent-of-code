type Input = Map<number, Set<number>>;

export function part1(input: Input) {
  for (let [id, to] of input.entries()) {
    for (let toId of to) {
      if (!input.has(toId)) input.set(toId, new Set<number>());
      input.get(toId)!.add(id);
    }
  }

  // Delete border edges until there's only 1 id
  while (input.size > 1) {
    const border: number[] = [];
    for (let [id, to] of input.entries()) {
      if (to.size <= 3) border.push(id);
    }

    for (let id of border) {
      for (let neighborId of input.get(id)!) {
        input.get(neighborId)!.delete(id);
      }
      input.delete(id);
    }
  }

  console.log('part1:', [...input.keys()][0]);
}

function bfs(input: Input, start: number): Map<number, number> {
  const dist = new Map<number, number>([[start, 0]]);
  const queue: number[] = [start];
  let head = 0;

  while (head < queue.length) {
    const id = queue[head++];
    const d = dist.get(id)!;
    for (const neighbor of input.get(id) ?? []) {
      if (!dist.has(neighbor)) {
        dist.set(neighbor, d + 1);
        queue.push(neighbor);
      }
    }
  }
  return dist;
}

export function part2(input: Input) {
  for (let [id, to] of input.entries()) {
    for (let toId of to) {
      if (!input.has(toId)) input.set(toId, new Set<number>());
      input.get(toId)!.add(id);
    }
  }

  type Point = { x: number; y: number };
  const manhattan = (a: Point, b: Point) => Math.abs(a.x - b.x) + Math.abs(a.y - b.y);

  const p1: Point = { x: 47, y: 30 };
  const p2: Point = { x: 29, y: 59 };
  const p3: Point = { x: 56, y: 35 };

  const distFrom1 = bfs(input, 1);
  const distFrom2 = bfs(input, 2);
  const distFrom3 = bfs(input, 3);
  const distFrom2026 = bfs(input, 2026);

  const d1 = distFrom1.get(2026)!;
  const d2 = distFrom2.get(2026)!;
  const d3 = distFrom3.get(2026)!;

  // 1. Collect all candidates matching lights 1, 2, and 3
  let matches: Point[] = [];
  for (let dx = -d1; dx <= d1; dx++) {
    const dy = d1 - Math.abs(dx);
    const candidates: Point[] =
      dy === 0
        ? [{ x: p1.x + dx, y: p1.y }]
        : [
            { x: p1.x + dx, y: p1.y + dy },
            { x: p1.x + dx, y: p1.y - dy },
          ];

    for (const pt of candidates) {
      if (manhattan(pt, p2) === d2 && manhattan(pt, p3) === d3) {
        matches.push(pt);
      }
    }
  }
  const cornerIds = [...input.entries()].filter(([, to]) => to.size === 2).map(([id]) => id);

  const topLeftId = cornerIds.find(
    id =>
      distFrom2.get(id)! - distFrom1.get(id)! === p2.x + p2.y - (p1.x + p1.y) &&
      distFrom3.get(id)! - distFrom1.get(id)! === p3.x + p3.y - (p1.x + p1.y)
  );

  if (topLeftId !== undefined) {
    const targetSum = p1.x + p1.y + distFrom2026.get(topLeftId)! - distFrom1.get(topLeftId)!;
    matches = matches.filter(pt => pt.x + pt.y === targetSum);
  }

  console.log('part2:', [matches[0].x, matches[0].y]);
}

function parseInput(inputString: string): Input {
  let lines = inputString.trim().split('\n');
  let input = new Map<number, Set<number>>();
  for (let line of lines) {
    let [idStr, rest] = line.split('-');
    let id = Number(idStr);
    const regex = /(\d+)/g;
    let groups = [...rest.matchAll(regex)].map(match => match.slice(1)).map(Number);
    if (!input.has(id)) input.set(id, new Set<number>());
    groups.forEach(n => input.get(id)!.add(n));
  }
  return input;
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
