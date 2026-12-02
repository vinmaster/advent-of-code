type Input = string[];

export function part1(input: Input) {
  let farm = 'roygbv';
  let index = 0;
  let distance = 0;

  for (let waypoint of input) {
    let waypointIndex = farm.indexOf(waypoint, index + 1);
    if (waypointIndex === -1) {
      distance += farm.length - index; // Add the rest
      index = 0; // Reset to the beginning
      waypointIndex = farm.indexOf(waypoint, index);
    }
    distance += waypointIndex - index;
    index = waypointIndex;
  }

  console.log('part1:', distance);
}

export function part2(input: Input) {
  let count = {} as Record<string, number>;
  for (let num of input) {
    count[num] = (count[num] || 0) + 1;
  }

  let getDistance = (farm: string, index: number, waypoint: string) => {
    let waypointIndex = farm.indexOf(waypoint, index + 1);
    let distance = 0;
    if (waypointIndex === -1) {
      distance += farm.length - index; // Add the rest
      index = 0; // Reset to the beginning
      waypointIndex = farm.indexOf(waypoint, index);
    }
    distance += waypointIndex - index;
    return distance;
  };

  let farm = 'roygbv';
  let index = 0;
  let distance = 0;

  while (Object.keys(count).length > 0) {
    let waypoints = Object.keys(count);
    let waypointDistances = waypoints.map(waypoint => ({
      waypoint,
      distance: getDistance(farm, index, waypoint),
    }));
    waypointDistances.sort((a, b) => b.distance - a.distance);
    let longest = waypointDistances[0];
    distance += longest.distance;
    index = farm.indexOf(longest.waypoint, index + 1);
    if (index === -1) {
      index = 0;
      index = farm.indexOf(longest.waypoint, index);
    }
    count[longest.waypoint]--;
    if (count[longest.waypoint] === 0) {
      delete count[longest.waypoint];
    }
  }

  console.log('part2:', distance);
}

function parseInput(inputString: string): Input {
  let chars = inputString.trim().split('');
  return chars;
}

async function main(useRealInput = true) {
  let inputString = '';
  try {
    // @ts-expect-error: next-line
    inputString = await Bun.file(`${import.meta.dir}/input.txt`).text();
  } catch (error) {
    useRealInput = false;
  }

  let testInput = `roygbvroygbvroygbv`;

  if (!useRealInput) inputString = testInput;

  part1(parseInput(inputString));
  part2(parseInput(inputString));
}

// await main(false);
await main();
