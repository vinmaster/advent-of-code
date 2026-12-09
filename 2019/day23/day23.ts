type Input = bigint[];

interface Packet {
  x: bigint;
  y: bigint;
}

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

const NETWORK_SIZE = 50;
const NAT_ADDRESS = 255n;

function createNetwork(program: Input): {
  computers: IntcodeComputer[];
  queues: Packet[][];
} {
  const computers: IntcodeComputer[] = [];
  const queues: Packet[][] = [];

  for (let addr = 0; addr < NETWORK_SIZE; addr++) {
    const computer = new IntcodeComputer(program);
    computer.addInput(addr);
    computers.push(computer);
    queues.push([]);
  }

  return { computers, queues };
}

function stepComputer(
  computer: IntcodeComputer,
  queue: Packet[]
): { sentPacket: boolean; receivedEmptyInput: boolean } {
  let sentPacket = false;
  let receivedEmptyInput = false;

  while (!computer.isHalted) {
    const status = computer.run();

    if (status === 'waiting_for_input') {
      const nextPacket = queue.shift();
      if (nextPacket) {
        computer.addInput(nextPacket.x);
        computer.addInput(nextPacket.y);
      } else {
        computer.addInput(-1n);
        receivedEmptyInput = true;
      }
      // Continue one step so opcode 3 consumes the queued values or -1n
      const afterInput = computer.run();
      if (afterInput === 'waiting_for_input') {
        return { sentPacket, receivedEmptyInput };
      }
      if (afterInput === 'has_output') {
        sentPacket = true;
      }
    } else if (status === 'has_output') {
      sentPacket = true;
    }

    if (computer.outputs.length === 3) {
      return { sentPacket: true, receivedEmptyInput };
    }
  }

  return { sentPacket, receivedEmptyInput };
}

function simulateNetwork(program: Input, stopOnFirstNatPacket: boolean): bigint {
  const { computers, queues } = createNetwork(program);
  let natPacket: Packet | null = null;
  let lastNatDeliveredY: bigint | null = null;

  while (true) {
    let anyActivity = false;
    let allIdleThisRound = true;

    for (let i = 0; i < NETWORK_SIZE; i++) {
      const computer = computers[i];
      if (computer.isHalted) continue;

      const hadQueuedPacket = queues[i].length > 0;
      const { sentPacket, receivedEmptyInput } = stepComputer(computer, queues[i]);

      if (sentPacket || hadQueuedPacket) {
        anyActivity = true;
      }

      if (!(queues[i].length === 0 && receivedEmptyInput && !sentPacket)) {
        allIdleThisRound = false;
      }

      while (computer.outputs.length >= 3) {
        const dest = computer.outputs.shift()!;
        const x = computer.outputs.shift()!;
        const y = computer.outputs.shift()!;

        if (dest === NAT_ADDRESS) {
          if (stopOnFirstNatPacket) {
            return y;
          }
          natPacket = { x, y };
        } else {
          const destIdx = Number(dest);
          if (destIdx >= 0 && destIdx < NETWORK_SIZE) {
            queues[destIdx].push({ x, y });
          }
        }
      }
    }

    if (!stopOnFirstNatPacket && !anyActivity && allIdleThisRound && natPacket !== null) {
      if (lastNatDeliveredY !== null && natPacket.y === lastNatDeliveredY) {
        return natPacket.y;
      }
      lastNatDeliveredY = natPacket.y;
      queues[0].push({ x: natPacket.x, y: natPacket.y });
    }
  }
}

export function part1(input: Input): bigint {
  const result = simulateNetwork(input, true);
  console.log('part1:', result.toString());
  return result;
}

export function part2(input: Input): bigint {
  const result = simulateNetwork(input, false);
  console.log('part2:', result.toString());
  return result;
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
