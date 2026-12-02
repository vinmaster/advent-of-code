type Input = number[];

export function part1(input: Input) {
  let count = {} as Record<number, number>;
  for (let num of input) {
    count[num] = (count[num] || 0) + 1;
  }
  let sorted = Object.entries(count).sort((a, b) => Number(b[1]) - Number(a[1]));

  console.log(
    'part1:',
    sorted
      .slice(0, 3)
      .map(([num, _]) => Number(num))
      .reduce((a, b) => a * b, 1)
  );
}

export function part2(input: Input) {
  let count = {} as Record<number, number>;
  for (let num of input) {
    count[num] = (count[num] || 0) + 1;
  }
  let sorted = Object.entries(count).sort((a, b) => Number(a[1]) - Number(b[1]));

  console.log(
    'part2:',
    sorted
      .slice(0, 3)
      .map(([num, _]) => Number(num))
      .reduce((a, b) => a * b, 1)
  );
}

function parseInput(inputString: string): Input {
  let lines = inputString.trim().split('\n').map(Number);
  return lines;
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `
57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
