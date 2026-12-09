type Type1 = { type: 1; location: string; coord: Coord };
type Type2 = { type: 2; location: string; from: string; delta: Coord };
type Type3 = { type: 3; location: string; between1: string; between2: string };
type Input = (Type1 | Type2 | Type3)[];
type Coord = [number, number];

function addCoord(c1: Coord, c2: Coord): Coord {
  return [c1[0] + c2[0], c1[1] + c2[1]];
}

function subCoord(c1: Coord, c2: Coord): Coord {
  return [c1[0] - c2[0], c1[1] - c2[1]];
}

function getMidpoint(c1: Coord, c2: Coord): Coord {
  return [(c1[0] + c2[0]) / 2, (c1[1] + c2[1]) / 2];
}

function getEndpoint(mid: Coord, known: Coord): Coord {
  return [2 * mid[0] - known[0], 2 * mid[1] - known[1]];
}

export function part1(input: Input) {
  let target = 'SHOVEL';
  let map = {} as Record<string, Coord>;

  while (map[target] === undefined) {
    for (let entry of input) {
      if (entry.type === 1) {
        map[entry.location] = entry.coord;
      } else if (entry.type === 2 && map[entry.from]) {
        map[entry.location] = addCoord(map[entry.from], entry.delta);
      } else if (entry.type === 3 && map[entry.between1] && map[entry.between2]) {
        map[entry.location] = getMidpoint(map[entry.between1], map[entry.between2]);
      }
      if (map[target]) {
        console.log('part1:', map[target]);
        return;
      }
    }
  }
  console.log('No solution found');
}

// Gaussian Elimination
function solveLinearSystem(rows: number, numVars: number, augMatrix: number[][]): number[] {
  const eps = 1e-9;
  const totalCols = numVars + 1;
  const m = augMatrix.map(r => [...r]);

  let pivotRow = 0;
  const pivotCols: number[] = [];

  for (let col = 0; col < numVars && pivotRow < rows; col++) {
    // Partial pivoting: find row with largest |m[r][col]| at or below pivotRow
    let bestRow = -1;
    let bestVal = eps;
    for (let r = pivotRow; r < rows; r++) {
      const absVal = Math.abs(m[r][col]);
      if (absVal > bestVal) {
        bestVal = absVal;
        bestRow = r;
      }
    }

    if (bestRow === -1) {
      continue;
    }

    if (bestRow !== pivotRow) {
      [m[pivotRow], m[bestRow]] = [m[bestRow], m[pivotRow]];
    }

    pivotCols.push(col);

    // Eliminate entries below pivotRow in this column
    const pivotVal = m[pivotRow][col];
    for (let r = pivotRow + 1; r < rows; r++) {
      const factor = m[r][col] / pivotVal;
      if (Math.abs(factor) <= eps) continue;
      m[r][col] = 0;
      for (let c = col + 1; c < totalCols; c++) {
        m[r][c] -= factor * m[pivotRow][c];
      }
    }

    pivotRow++;
  }

  // Back-substitution (free variables default to 0 if underdetermined)
  const solution = new Array<number>(numVars).fill(0);
  for (let i = pivotCols.length - 1; i >= 0; i--) {
    const pCol = pivotCols[i];
    let sum = m[i][numVars];
    for (let c = pCol + 1; c < numVars; c++) {
      sum -= m[i][c] * solution[c];
    }
    solution[pCol] = sum / m[i][pCol];
  }

  return solution;
}

export function part2(input: Input) {
  const target = 'X';
  const map: Record<string, Coord> = {};

  // Resolve everything possible via direct propagation
  let changed = true;
  while (map[target] === undefined && changed) {
    changed = false;
    for (const entry of input) {
      if (entry.type === 1) {
        if (!map[entry.location]) {
          map[entry.location] = entry.coord;
          changed = true;
        }
      } else if (entry.type === 2) {
        if (map[entry.from] && !map[entry.location]) {
          map[entry.location] = addCoord(map[entry.from], entry.delta);
          changed = true;
        } else if (map[entry.location] && !map[entry.from]) {
          map[entry.from] = subCoord(map[entry.location], entry.delta);
          changed = true;
        }
      } else if (entry.type === 3) {
        if (map[entry.between1] && map[entry.between2] && !map[entry.location]) {
          map[entry.location] = getMidpoint(map[entry.between1], map[entry.between2]);
          changed = true;
        } else if (map[entry.location] && map[entry.between1] && !map[entry.between2]) {
          map[entry.between2] = getEndpoint(map[entry.location], map[entry.between1]);
          changed = true;
        } else if (map[entry.location] && map[entry.between2] && !map[entry.between1]) {
          map[entry.between1] = getEndpoint(map[entry.location], map[entry.between2]);
          changed = true;
        }
      }

      if (map[target]) {
        console.log('part2:', map[target]);
        return;
      }
    }
  }

  // Collect remaining unresolved equations (Type 2 and Type 3)
  const unresolved = input.filter(
    (e): e is Type2 | Type3 =>
      (e.type === 2 && (!map[e.location] || !map[e.from])) ||
      (e.type === 3 && (!map[e.location] || !map[e.between1] || !map[e.between2]))
  );

  // Find the connected component of locations containing 'X' via BFS
  const adj = new Map<string, Set<string>>();
  const link = (a: string, b: string) => {
    if (!adj.has(a)) adj.set(a, new Set());
    if (!adj.has(b)) adj.set(b, new Set());
    adj.get(a)!.add(b);
    adj.get(b)!.add(a);
  };

  for (const e of unresolved) {
    if (e.type === 2) {
      link(e.location, e.from);
    } else {
      link(e.location, e.between1);
      link(e.location, e.between2);
      link(e.between1, e.between2);
    }
  }

  const visited = new Set<string>([target]);
  const queue: string[] = [target];
  while (queue.length > 0) {
    const curr = queue.shift()!;
    for (const next of adj.get(curr) ?? []) {
      if (!visited.has(next)) {
        visited.add(next);
        queue.push(next);
      }
    }
  }

  // Filter unresolved equations to only those in X's connected component
  const componentEqs = unresolved.filter(e =>
    e.type === 2
      ? visited.has(e.location) && visited.has(e.from)
      : visited.has(e.location) && visited.has(e.between1) && visited.has(e.between2)
  );

  // Index only unknown locations in this component
  const unknowns: string[] = [];
  const varIndex = new Map<string, number>();
  for (const loc of visited) {
    if (!map[loc]) {
      varIndex.set(loc, unknowns.length);
      unknowns.push(loc);
    }
  }

  const targetIdx = varIndex.get(target);
  if (targetIdx === undefined) {
    console.log('No solution found');
    return;
  }

  // Build augmented matrices for axis 0 (x) and axis 1 (y)
  const buildAxisMatrix = (axis: 0 | 1): number[][] => {
    const matrix: number[][] = [];

    for (const eq of componentEqs) {
      const row = new Array<number>(unknowns.length + 1).fill(0);
      let rhs = 0;

      const addTerm = (loc: string, coeff: number) => {
        if (map[loc]) {
          // Move known coordinate to right-hand side: coeff * known + ... = rhs  =>  rhs -= coeff * known
          rhs -= coeff * map[loc][axis];
        } else {
          const idx = varIndex.get(loc);
          if (idx !== undefined) {
            row[idx] += coeff;
          }
        }
      };

      if (eq.type === 2) {
        // location - from = delta  =>  1*location - 1*from = delta
        addTerm(eq.location, 1);
        addTerm(eq.from, -1);
        rhs += eq.delta[axis];
      } else {
        // location = (between1 + between2) / 2  =>  2*location - between1 - between2 = 0
        addTerm(eq.location, 2);
        addTerm(eq.between1, -1);
        addTerm(eq.between2, -1);
      }

      row[unknowns.length] = rhs;
      matrix.push(row);
    }

    return matrix;
  };

  const numRows = componentEqs.length;
  const numVars = unknowns.length;

  const solX = solveLinearSystem(numRows, numVars, buildAxisMatrix(0));
  const solY = solveLinearSystem(numRows, numVars, buildAxisMatrix(1));

  const result: Coord = [Math.round(solX[targetIdx]), Math.round(solY[targetIdx])];
  map[target] = result;
  console.log('part2:', result);
}

function parseInput(inputString: string): Input {
  let lines = inputString.trim().split('\n');
  let input = [] as Input;
  for (let line of lines) {
    if (line.includes('at')) {
      const match = line.match(/(\w+) is at (\d+),(\d+)/)!;
      const [location, x, y] = match.slice(1);
      input.push({ type: 1, location, coord: [Number(x), Number(y)] });
    } else if (line.includes('between')) {
      const match = line.match(/(\w+) is between (\w+) and (\w+)/)!;
      const [location, between1, between2] = match.slice(1);
      input.push({ type: 3, location, between1, between2 });
    } else {
      const match = line.match(/(\w+) is (.\d+),(.\d+) from (\w+)/)!;
      const [location, deltaX, deltaY, from] = match.slice(1);
      input.push({ type: 2, location, delta: [Number(deltaX), Number(deltaY)], from });
    }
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

  let testInput = `A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
