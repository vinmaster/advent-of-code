type Input = bigint[];

class IntcodeComputer {
  memory: bigint[];
  pointer = 0n;
  relativeBase = 0n;
  inputs: bigint[] = [];
  outputs: bigint[] = [];
  isHalted = false;

  constructor(program: Input) {
    this.memory = [...program];
  }

  getMem(address: bigint): bigint {
    if (address < 0n) {
      throw new Error(`Invalid memory address: ${address}`);
    }
    while (address >= BigInt(this.memory.length)) {
      this.memory.push(0n);
    }
    return this.memory[Number(address)];
  }

  setMem(address: bigint, value: bigint | number): void {
    if (address < 0n) {
      throw new Error(`Invalid memory address: ${address}`);
    }
    while (address >= BigInt(this.memory.length)) {
      this.memory.push(0n);
    }
    this.memory[Number(address)] = BigInt(value);
  }

  getParam(mode: string, offset: bigint): bigint {
    let p = this.getMem(this.pointer + offset);
    switch (Number(mode)) {
      case 0: // Position Mode
        return this.getMem(p);
      case 1: // Immediate Mode
        return p;
      case 2: // Relative Mode
        return this.getMem(this.relativeBase + p);
      default:
        throw new Error(`Unknown parameter mode: ${mode}`);
    }
  }

  getWriteAddress(mode: string, offset: bigint): bigint {
    let p = this.getMem(this.pointer + offset);
    switch (Number(mode)) {
      case 0: // Position Mode
        return p;
      case 2: // Relative Mode
        return this.relativeBase + p;
      default:
        throw new Error(`Unknown write parameter mode: ${mode}`);
    }
  }

  addInput(inputValue: bigint | number): void {
    this.inputs.push(BigInt(inputValue));
  }

  run(): 'waiting_for_input' | 'has_output' | 'halted' {
    while (!this.isHalted) {
      let instruction = this.getMem(this.pointer).toString().padStart(5, '0');
      let opcode = Number(instruction.slice(-2));
      let [mode3, mode2, mode1] = instruction.slice(0, 3);

      switch (opcode) {
        case 1: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          let outAddr = this.getWriteAddress(mode3, 3n);
          this.setMem(outAddr, val1 + val2);
          this.pointer += 4n;
          break;
        }
        case 2: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          let outAddr = this.getWriteAddress(mode3, 3n);
          this.setMem(outAddr, val1 * val2);
          this.pointer += 4n;
          break;
        }
        case 3: {
          if (this.inputs.length === 0) {
            return 'waiting_for_input';
          }
          let inputVal = this.inputs.shift()!;
          let outAddr = this.getWriteAddress(mode1, 1n);
          this.setMem(outAddr, inputVal);
          this.pointer += 2n;
          break;
        }
        case 4: {
          let outputVal = this.getParam(mode1, 1n);
          this.outputs.push(outputVal);
          this.pointer += 2n;
          return 'has_output';
        }
        case 5: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          this.pointer = val1 !== 0n ? val2 : this.pointer + 3n;
          break;
        }
        case 6: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          this.pointer = val1 === 0n ? val2 : this.pointer + 3n;
          break;
        }
        case 7: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          let outAddr = this.getWriteAddress(mode3, 3n);
          this.setMem(outAddr, val1 < val2 ? 1n : 0n);
          this.pointer += 4n;
          break;
        }
        case 8: {
          let val1 = this.getParam(mode1, 1n);
          let val2 = this.getParam(mode2, 2n);
          let outAddr = this.getWriteAddress(mode3, 3n);
          this.setMem(outAddr, val1 === val2 ? 1n : 0n);
          this.pointer += 4n;
          break;
        }
        case 9: {
          let val1 = this.getParam(mode1, 1n);
          this.relativeBase += val1;
          this.pointer += 2n;
          break;
        }
        case 99: {
          this.isHalted = true;
          return 'halted';
        }
        default:
          throw new Error(`Unknown opcode: ${opcode} at ${this.pointer}`);
      }
    }
    return 'halted';
  }
}

/**
 * Checks a single (x, y) coordinate.
 * Creates a new computer instance, gives it the inputs,
 * runs it, and returns the single output.
 */
function checkPoint(program: Input, x: number, y: number): number {
  let computer = new IntcodeComputer(program);
  computer.addInput(x);
  computer.addInput(y);
  computer.run();

  return computer.outputs.length > 0 ? Number(computer.outputs[0]) : 0;
}

export function part1(input: Input) {
  let affectedPoints = 0;

  for (let y = 0; y < 50; y++) {
    for (let x = 0; x < 50; x++) {
      if (checkPoint(input, x, y) === 1) {
        affectedPoints++;
      }
    }
  }

  console.log('part1:', affectedPoints);
}

export function part2(input: Input) {
  let x = 0;
  let y = 99;

  while (true) {
    // Slide right until we hit the left edge of the beam for this row
    while (checkPoint(input, x, y) === 0) {
      x++;
    }

    // If the top-right corner is also in the beam, the 100x100 square fits
    if (checkPoint(input, x + 99, y - 99) === 1) {
      const topLeftX = x;
      const topLeftY = y - 99;
      console.log('part2:', topLeftX * 10000 + topLeftY);
      return;
    }

    y++;
  }
}

function parseInput(inputString: string): Input {
  let input = inputString.trim().split(',').map(BigInt);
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

  let testInput = ``;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
