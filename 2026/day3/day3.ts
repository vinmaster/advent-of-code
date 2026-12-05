type Input = string[][];

function insideGrid(grid: Input, row: number, col: number): boolean {
  return row >= 0 && row < grid.length && col >= 0 && col < grid[0].length;
}

export function part1(grid: Input) {
  let rows = grid.length;
  let cols = grid[0].length;
  let trees = 0;

  let checkTree = (grid: Input, row: number, col: number, size: number): boolean => {
    // Only scan down and right to not repeat previous checks
    let directions = [
      [1, 0], // down
      [0, 1], // right
      [1, 1], // down-right diagonal
    ];
    let coords = directions.map(([dr, dc]) => [row + dr * size, col + dc * size]);
    return coords.every(([r, c]) => insideGrid(grid, r, c) && grid[r][c] === '#');
  };

  for (let row = 0; row < rows; row++) {
    for (let col = 0; col < cols; col++) {
      for (let size = 1; size < rows; size++) {
        if (grid[row][col] === '#' && checkTree(grid, row, col, size)) {
          trees++;
        }
      }
    }
  }
  console.log('part1:', trees);
}

export function part2(grid: Input) {
  let rows = grid.length;
  let cols = grid[0].length;
  let trees = 0;
  let allCoords: [number, number][] = [];

  // Collect all coordinates of trees
  for (let row = 0; row < rows; row++) {
    for (let col = 0; col < cols; col++) {
      if (grid[row][col] === '#') {
        allCoords.push([row, col]);
      }
    }
  }

  // Rotate a coord point (cr, cc) around a pivot (pr, pc) by 90 degrees clockwise
  let rotate90FromPivot = (pr: number, pc: number, cr: number, cc: number): [number, number] => {
    let dr = cr - pr;
    let dc = cc - pc;
    return [pr + dc, pc - dr];
  };
  // Rotate a coord point (cr, cc) around a pivot (pr, pc) by 90 degrees counter-clockwise
  let rotate90CCWFromPivot = (pr: number, pc: number, cr: number, cc: number): [number, number] => {
    let dr = cr - pr;
    let dc = cc - pc;
    return [pr - dc, pc + dr];
  };

  let checkTree = (
    grid: Input,
    topLeftCoord: [number, number],
    topRightCoord: [number, number]
  ): boolean => {
    let bottomLeftCoord = rotate90FromPivot(
      topLeftCoord[0],
      topLeftCoord[1],
      topRightCoord[0],
      topRightCoord[1]
    );
    let bottomRightCoord = rotate90CCWFromPivot(
      topRightCoord[0],
      topRightCoord[1],
      topLeftCoord[0],
      topLeftCoord[1]
    );

    /*
From topLeftCoord to topRightCoord
    delta col
    ___

....#.. |
....... | delta row
#...... |
....... |
......# |
.......
..#....
*/
    let coords = [topLeftCoord, topRightCoord, bottomLeftCoord, bottomRightCoord];
    return coords.every(([r, c]) => insideGrid(grid, r, c) && grid[r][c] === '#');
  };

  for (let row = 0; row < rows; row++) {
    for (let col = 0; col < cols; col++) {
      // Loop all coords of tree below and right of the current coord to prevent double counting
      for (let coord of allCoords.filter(([r, c]) => r >= row && c > col)) {
        if ([row, col].toString() === coord.toString()) continue; // Skip the same coordinate
        if (grid[row][col] === '#' && checkTree(grid, [row, col], coord)) {
          trees++;
        }
      }
    }
  }
  console.log('part2:', trees);
}

function parseInput(inputString: string): Input {
  let grid = inputString
    .trim()
    .split('\n')
    .map(line => line.split(''));
  return grid;
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `#.#.#
.....
#.#.#
.....
#.#.#`;
  testInput = `#..#..#
.......
.......
#..#..#
.......
.......
#..#..#`;
  testInput = `..#....
....#..
.#....#
...#...
#....#.
..#....
....#..`;
  testInput = `#######
#######
#######
#######
#######
#######
#######`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
