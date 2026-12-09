type Input = { seed: string; start: number; length: number };

function charAt(seed: string, targetIdx: number): string {
  // Find the smallest step N where total length after N steps > targetIdx.
  // Initial length before step 1 is seed.length; each step n adds n chars.
  let len = seed.length;
  let n = 0;
  const steps: { prevLen: number; n: number }[] = [];

  while (len <= targetIdx) {
    n += 1;
    steps.push({ prevLen: len, n });
    len += n;
  }

  let idx = targetIdx;
  for (let i = steps.length - 1; i >= 0; i--) {
    const { prevLen, n: stepN } = steps[i];
    if (idx >= prevLen) {
      const offset = idx - prevLen;
      idx = 2 * stepN - 2 - offset;
    }
  }

  return seed[idx];
}

export function part1(input: Input) {
  let string = input.seed;

  for (let n = 1; string.length < input.start + input.length; n++) {
    let next = string
      .slice(n - 1, n - 1 + n)
      .split('')
      .reverse()
      .join('');
    string += next;
  }
  let passward = string.slice(input.start - 1, input.start - 1 + input.length);
  console.log('part1:', passward);
}

export function part2(input: Input) {
  const start = input.start + 100000000000000;
  const startIdx = start - 1;
  let password = '';

  for (let i = 0; i < input.length; i++) {
    password += charAt(input.seed, startIdx + i);
  }

  console.log('part2:', password);
}

function parseInput(inputString: string): Input {
  let lines = inputString.trim().split('\n');
  let parts = lines.map(line => line.split(': ')[1]);
  return { seed: parts[0], start: Number(parts[1]), length: Number(parts[2]) };
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `Seed: abcde
Password start: 60
Password length: 8`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
