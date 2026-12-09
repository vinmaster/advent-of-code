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

function sendAscii(computer: IntcodeComputer, lines: string[]): void {
  const payload = lines.join('\n') + '\n';
  for (const ch of payload) {
    computer.addInput(ch.charCodeAt(0));
  }
}

function runSpringdroid(program: Input, scriptLines: string[]): bigint {
  const computer = new IntcodeComputer(program);
  let sentScript = false;

  while (!computer.isHalted) {
    const state = computer.run();
    if (state === 'waiting_for_input') {
      if (!sentScript) {
        sendAscii(computer, scriptLines);
        sentScript = true;
      } else {
        const debugText = computer.outputs
          .filter(v => v >= 0n && v <= 127n)
          .map(v => String.fromCharCode(Number(v)))
          .join('');
        console.error(debugText);
        throw new Error('Springdroid requested more input unexpectedly.');
      }
    }
  }

  let asciiText = '';
  let hullDamage: bigint | null = null;

  for (const value of computer.outputs) {
    if (value >= 0n && value <= 127n) {
      asciiText += String.fromCharCode(Number(value));
    } else {
      hullDamage = value;
    }
  }

  if (hullDamage === null) {
    console.log(asciiText);
    throw new Error('Springdroid fell into space before completing the hull.');
  }

  return hullDamage;
}

export function part1(input: Input): bigint {
  const walkProgram = ['NOT A J', 'NOT B T', 'OR T J', 'NOT C T', 'OR T J', 'AND D J', 'WALK'];

  const damage = runSpringdroid(input, walkProgram);
  console.log('part1:', damage.toString());
  return damage;
}

export function part2(input: Input): bigint {
  const runProgram = [
    'NOT A J',
    'NOT B T',
    'OR T J',
    'NOT C T',
    'OR T J',
    'AND D J',
    'NOT E T',
    'NOT T T',
    'OR H T',
    'AND T J',
    'RUN',
  ];

  const damage = runSpringdroid(input, runProgram);
  console.log('part2:', damage.toString());
  return damage;
}

function parseInput(inputString: string): Input {
  return inputString.trim().split(',').map(BigInt);
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch {
    useRealInput = false;
  }

  const testInput = ``;
  if (!useRealInput) inputString = testInput;

  const program = parseInput(inputString);
  part1(program);
  part2(program);
}

await main();
