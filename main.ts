import fs from 'fs';
import path from 'path';
import type { Subprocess } from 'bun';

let proc: Subprocess | undefined;
process.on('SIGINT', () => {
  console.log('\nCtrl-C was pressed');
  if (proc) proc.kill();
  process.exit();
});

function getDefaultAoCDate(): { year: number; day: number } {
  // Puzzles unlock at 00:00 EST (UTC-5)
  const est = new Date(Date.now() - 5 * 60 * 60 * 1000);
  let year = est.getUTCFullYear();
  const day = est.getUTCDate();

  // If not December (month 11), default to last year's puzzles
  if (est.getUTCMonth() !== 11) {
    year -= 1;
  }

  return { year, day };
}

const [, , arg1, arg2] = Bun.argv;
const defaultDate = getDefaultAoCDate();

let year: number;
let day: number;

if (arg1 === undefined && arg2 === undefined) {
  // No params: use current AoC date
  ({ year, day } = defaultDate);
} else if (arg2 === undefined) {
  // One param: day only
  year = defaultDate.year;
  day = parseInt(arg1, 10);
} else {
  // Two params: year and day
  year = parseInt(arg1, 10);
  day = parseInt(arg2, 10);
}

if (Number.isNaN(year) || Number.isNaN(day)) {
  console.error(`Input error: invalid year (${arg1}) or day (${arg2})`);
  process.exit(1);
}

console.log(`Running puzzle for year=${year} day=${day}`);
const puzzlePath = path.join(process.cwd(), year.toString(), `day${day}`);

if (!fs.existsSync(puzzlePath)) {
  console.error(`Input error: path doesn't exist '${puzzlePath}'`);
  process.exit(1);
}

let filename = `day${day}.ts`;
if (!(await Bun.file(path.join(puzzlePath, filename)).exists())) {
  filename = `day${day}.js`;
  if (!(await Bun.file(path.join(puzzlePath, filename)).exists())) {
    console.error(
      `Input error: could not find 'day${day}.ts' or 'day${day}.js' in '${puzzlePath}'`
    );
    process.exit(1);
  }
}

console.time('⬅️ Finished in');

const delay = 10000;
const timeoutId = setTimeout(() => {
  if (proc) proc.kill();
  console.log(`Proc ran over ${delay}ms`);
}, delay);

proc = Bun.spawn(['bun', filename], {
  cwd: puzzlePath,
  stdin: null,
  stdout: 'inherit',
  stderr: 'inherit',
  onExit(proc, exitCode) {
    if (exitCode !== 0) {
      console.log('Proc killed:', proc.killed, 'Exit code:', exitCode);
    } else {
      console.timeEnd('⬅️ Finished in');
    }
    clearTimeout(timeoutId);
  },
});
