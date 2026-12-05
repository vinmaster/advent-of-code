type Input = string[];

function findInstructions(barcode: string): string {
  for (let k = 1; k <= barcode.length; k++) {
    let instructions = Array(k).fill('?');
    let found = true;

    for (let i = 0; i < barcode.length; i++) {
      let index = i % k;

      if (instructions[index] === '?') {
        instructions[index] = barcode[i];
      } else if (barcode[i] === '?') {
        continue;
      } else if (instructions[index] !== barcode[i]) {
        found = false;
        break;
      }
    }

    if (found) {
      return instructions.join('');
    }
  }
  return '';
}

export function part1(input: Input) {
  console.log(
    'part1:',
    input.map(barcode => findInstructions(barcode).length).reduce((a, b) => a + b)
  );
}

export function part2(input: Input) {
  let barcode = input.join('');

  console.log('part2:', findInstructions(barcode).length);
}

function parseInput(inputString: string): Input {
  let input = inputString.trim().split('\n');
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

  let testInput = `rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???`;

  testInput = `rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
