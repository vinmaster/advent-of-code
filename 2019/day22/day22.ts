type Type1 = { type: 1 };
type Type2 = { type: 2; n: number };
type Type3 = { type: 3; n: number };
type Input = (Type1 | Type2 | Type3)[];

function cut(deck: number[], n: number) {
  return deck.slice(n, deck.length).concat(deck.slice(0, n));
}

function increment(deck: number[], n: number) {
  let newDeck = Array.from(Array(deck.length));
  for (
    let index = 0, newIndex = 0;
    index < deck.length;
    index++, newIndex = (newIndex + n) % deck.length
  ) {
    newDeck[newIndex] = deck[index];
  }
  return newDeck;
}

export function part1(input: Input) {
  let size = 10007;
  let deck = Array.from(Array(size).keys());
  for (let technique of input) {
    if (technique.type === 1) {
      deck = deck.reverse();
    } else if (technique.type === 2) {
      deck = cut(deck, technique.n);
    } else if (technique.type === 3) {
      deck = increment(deck, technique.n);
    }
  }
  console.log('part1:', deck.indexOf(2019));
}

function mod(a: bigint, m: bigint): bigint {
  return ((a % m) + m) % m;
}

function modPow(base: bigint, exp: bigint, m: bigint): bigint {
  let result = 1n;
  let b = mod(base, m);
  let e = exp;
  while (e > 0n) {
    if (e & 1n) result = (result * b) % m;
    b = (b * b) % m;
    e >>= 1n;
  }
  return result;
}

export function part2(input: Input) {
  const DECK_SIZE = 119315717514047n;
  const SHUFFLE_COUNT = 101741582076661n;
  const TARGET_POS = 2020n;
  const m = DECK_SIZE;
  let a = 1n;
  let b = 0n;

  for (const technique of input) {
    if (technique.type === 1) {
      b = mod(b - a, m);
      a = mod(-a, m);
    } else if (technique.type === 2) {
      const n = BigInt(technique.n);
      b = mod(b + a * n, m);
    } else if (technique.type === 3) {
      const n = BigInt(technique.n);
      const inv = modPow(n, m - 2n, m);
      a = mod(a * inv, m);
    }
  }

  const A = modPow(a, SHUFFLE_COUNT, m);
  const geomSum =
    mod(a - 1n, m) === 0n
      ? mod(SHUFFLE_COUNT, m)
      : mod(mod(A - 1n, m) * modPow(a - 1n, m - 2n, m), m);
  const B = mod(b * geomSum, m);

  const answer = mod(A * TARGET_POS + B, m);
  console.log('part2:', answer.toString());
}

function parseInput(inputString: string): Input {
  let lines = inputString.trim().split('\n');
  let input = [] as Input;
  for (let line of lines) {
    if (line === 'deal into new stack') {
      input.push({ type: 1 });
    } else if (line.includes('cut')) {
      input.push({ type: 2, n: Number(line.split('cut ')[1]) });
    } else {
      input.push({ type: 3, n: Number(line.split('increment ')[1]) });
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

  let testInput = `deal into new stack
cut -2
deal with increment 7
cut 8
cut -4
deal with increment 7
cut 3
deal with increment 9
deal with increment 3
cut -1`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
