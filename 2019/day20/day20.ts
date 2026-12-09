type Input = string[];
type Maze = string[][];
type Coord = [number, number];

const DIRS: Coord[] = [
  [-1, 0], // up
  [1, 0], // down
  [0, -1], // left
  [0, 1], // right
];

function isAlpha(char: any): boolean {
  if (typeof char !== 'string' || char.length === 0) return false;
  const code = char.charCodeAt(0);
  return (code >= 65 && code <= 90) || (code >= 97 && code <= 122);
}

function outsideMaze(maze: Maze, coord: Coord): boolean {
  let [row, col] = coord;
  return maze[row] === undefined || maze[row][col] === undefined || maze[row][col] !== '.';
}

function addCoord(c1: Coord, c2: Coord): Coord {
  return [c1[0] + c2[0], c1[1] + c2[1]];
}

function parseMaze(input: Input) {
  const maze = input.map(line => line.split(''));
  const labelToCoords = new Map<string, Coord[]>();

  for (let r = 0; r < maze.length; r++) {
    for (let c = 0; c < maze[r].length; c++) {
      if (maze[r][c] !== '.') continue;

      for (const [dr, dc] of DIRS) {
        const first = maze[r + dr]?.[c + dc];
        if (!isAlpha(first)) continue;

        const second = maze[r + 2 * dr][c + 2 * dc];
        const label = dr + dc < 0 ? second + first : first + second;

        const list = labelToCoords.get(label) ?? [];
        list.push([r, c]);
        labelToCoords.set(label, list);
        break; // Each '.' tile has at most one portal label
      }
    }
  }

  const start = labelToCoords.get('AA')![0];
  const end = labelToCoords.get('ZZ')![0];
  const portals = new Map<string, Coord>();

  for (const [label, coords] of labelToCoords) {
    if (label === 'AA' || label === 'ZZ') continue;
    const [a, b] = coords;
    portals.set(a.toString(), b);
    portals.set(b.toString(), a);
  }

  return { maze, start, end, portals };
}

function isOuter(maze: Maze, [r, c]: Coord): boolean {
  return r === 2 || r === maze.length - 3 || c === 2 || c === maze[0].length - 3;
}

export function part1(input: Input) {
  let { maze, start, end, portals } = parseMaze(input);

  type State = {
    coord: Coord;
    distance: number;
  };
  let visited = new Set<string>([start.toString()]);
  let queue: State[] = [{ coord: start, distance: 0 }];

  while (queue.length > 0) {
    const { coord, distance } = queue.shift()!;

    // Found end portal
    if (coord.toString() === end.toString()) {
      console.log('part1:', distance);
      return;
    }

    // Take 1 step
    let neighbors = [] as Coord[];
    for (let dir of DIRS) {
      let nextCoord = addCoord(coord, dir);
      if (!outsideMaze(maze, nextCoord)) {
        neighbors.push(nextCoord);
      }
    }
    let jumpPortal = portals.get(coord.toString());
    if (jumpPortal) {
      neighbors.push(jumpPortal);
    }

    for (let nextCoord of neighbors) {
      if (!visited.has(nextCoord.toString())) {
        visited.add(nextCoord.toString());
        queue.push({ coord: nextCoord, distance: distance + 1 });
      }
    }
  }

  console.log('part1: no path found');
}

export function part2(input: Input) {
  const { maze, start, end, portals } = parseMaze(input);

  const endKey = end.toString();
  const stateKey = ([r, c]: Coord, level: number) => `${r},${c},${level}`;

  const visited = new Set<string>([stateKey(start, 0)]);
  const queue: { coord: Coord; level: number; distance: number }[] = [
    { coord: start, level: 0, distance: 0 },
  ];

  // Using a head index avoids O(n) array shifting on larger Part 2 queues
  let head = 0;
  while (head < queue.length) {
    const { coord, level, distance } = queue[head++];

    if (level === 0 && coord.toString() === endKey) {
      console.log('part2:', distance);
      return distance;
    }

    // 1. Walk to adjacent '.' tiles on the same level
    for (const dir of DIRS) {
      const nextCoord = addCoord(coord, dir);
      if (outsideMaze(maze, nextCoord)) continue;

      const key = stateKey(nextCoord, level);
      if (!visited.has(key)) {
        visited.add(key);
        queue.push({ coord: nextCoord, level, distance: distance + 1 });
      }
    }

    // 2. Step through a portal (changes level by +1 or -1)
    const portalDest = portals.get(coord.toString());
    if (portalDest) {
      const nextLevel = isOuter(maze, coord) ? level - 1 : level + 1;
      if (nextLevel >= 0) {
        const key = stateKey(portalDest, nextLevel);
        if (!visited.has(key)) {
          visited.add(key);
          queue.push({ coord: portalDest, level: nextLevel, distance: distance + 1 });
        }
      }
    }
  }

  console.log('part2: no path found');
  return -1;
}

function parseInput(inputString: string): Input {
  return inputString.replace(/\r?\n$/, '').split(/\r?\n/);
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `         A           
         A           
  #######.#########  
  #######.........#  
  #######.#######.#  
  #######.#######.#  
  #######.#######.#  
  #####  B    ###.#  
BC...##  C    ###.#  
  ##.##       ###.#  
  ##...DE  F  ###.#  
  #####    G  ###.#  
  #########.#####.#  
DE..#######...###.#  
  #.#########.###.#  
FG..#########.....#  
  ###########.#####  
             Z       
             Z       `;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
