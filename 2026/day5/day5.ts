type Input = string[];

/**
 * Generates all permutations with replacement of a specific size (Iterative).
 * Uses a Stack-based Depth-First Search (DFS) to simulate recursion.
 * Order matters, and elements can be reused.
 */
function getPermutationsWithReplacement<T>(elements: T[], size: number): T[][] {
  if (size === 0) return [[]];
  if (elements.length === 0) return [];

  const results: T[][] = [];
  const stack: T[][] = [[]];

  while (stack.length > 0) {
    const current = stack.pop()!;

    if (current.length === size) {
      results.push(current);
      continue;
    }

    for (let i = elements.length - 1; i >= 0; i--) {
      stack.push([...current, elements[i]]);
    }
  }

  return results;
}

function applyButton(value: number, button: string): number {
  button = button.slice(1, -1); // Remove brackets
  let newValue = 0;

  if (button.includes('*')) {
    let multiplier = parseInt(button.slice(1), 10);
    newValue = value * multiplier;
  } else if (button.includes('/')) {
    let divisor = parseInt(button.slice(1), 10);
    newValue = Math.floor(value / divisor);
  } else if (button.includes('->')) {
    let [from, to] = button.split('->');
    newValue = parseInt(value.toString().replaceAll(from, to), 10);
  } else if (button === 'oct') {
    newValue = parseInt(value.toString(8), 10);
  } else if (button === 'bksp') {
    newValue = Math.floor(value / 10);
  } else {
    newValue = parseInt(value.toString() + button, 10);
  }

  if (newValue > 9999) return value;
  return newValue;
}

export function part1(input: Input) {
  let values = [0];
  for (let buttons of getPermutationsWithReplacement(input, 3)) {
    let value = buttons.reduce((value, button) => applyButton(value, button), 0);
    if (values.includes(value)) continue; // Skip duplicates
    values.push(value);
  }
  console.log(
    'part1:',
    values.reduce((a, b) => a + b)
  );
}

export function part2(input: Input) {
  type State = {
    value: number;
    buttons: string[];
  };
  let visited = new Map<number, State>();
  let queue: State[] = [{ value: 0, buttons: [] }];

  while (queue.length > 0) {
    let nextQueue: State[] = [];
    for (let state of queue) {
      for (let button of input) {
        let newValue = applyButton(state.value, button);
        if (!visited.has(newValue)) {
          let newState = { value: newValue, buttons: [...state.buttons, button] };
          visited.set(newValue, newState);
          nextQueue.push(newState);
        }
      }
    }
    queue = nextQueue;
  }

  let values = Array.from(visited.keys());
  console.log(
    'part2:',
    values.reduce((a, b) => a + b)
  );
}

function parseInput(inputString: string): Input {
  let input = inputString.trim().split(' ');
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

  let testInput = `[9] [*9] [/2] [1->9] [oct] [bksp]`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();

/*
DFS version

  const stack: State[] = [{ value: 0, buttons: [] }];
  while (stack.length > 0) {
    const state = stack.pop()!;
    for (const button of input) {
      const newValue = applyButton(state.value, button);
      if (!visited.has(newValue)) {
        const newState = { value: newValue, buttons: [...state.buttons, button] };
        visited.set(newValue, newState);
        stack.push(newState);
      }
    }
  }

*/
