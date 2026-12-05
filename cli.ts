import fs from 'fs';
import path from 'path';
import type { Subprocess } from 'bun';

// -----------------------------------------------------------------
// ## 1. Global Setup
// -----------------------------------------------------------------

let proc: Subprocess | undefined;
process.on('SIGINT', () => {
  console.log('\nCtrl-C was pressed');
  if (proc) proc.kill();
  process.exit();
});

interface Config {
  SESSION_ID: string;
  USER_AGENT?: string;
}

interface Options {
  year: number;
  day: number;
  overwrite: boolean;
  help: boolean;
}

interface ParsedArgs {
  command: string;
  options: Options;
  args: string[];
}

// -----------------------------------------------------------------
// ## 2. Configuration & Utilities
// -----------------------------------------------------------------

async function loadConfig(): Promise<Config> {
  const configPath = 'config.json';
  if (!(await Bun.file(configPath).exists())) {
    console.error("Error: 'config.json' not found. Please create one with your SESSION_ID.");
    process.exit(1);
  }
  const config = await Bun.file(configPath).json();
  if (!config.SESSION_ID) {
    console.error("Error: 'SESSION_ID' missing from config.json");
    process.exit(1);
  }
  return config;
}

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

function getPuzzlePath(year: number, day: number): string {
  return path.join(process.cwd(), year.toString(), `day${day}`);
}

function maybeCreateDirectory(year: number, day: number) {
  const yearDirectory = path.join(process.cwd(), year.toString());
  const puzzlePath = getPuzzlePath(year, day);
  if (!fs.existsSync(yearDirectory)) {
    fs.mkdirSync(yearDirectory);
  }
  if (!fs.existsSync(puzzlePath)) {
    fs.mkdirSync(puzzlePath);
  }
}

function getAoCHeaders(config: Config): Record<string, string> {
  const headers: Record<string, string> = {
    cookie: `session=${config.SESSION_ID}`,
  };
  if (config.USER_AGENT) {
    headers['user-agent'] = config.USER_AGENT;
  }
  return headers;
}

// -----------------------------------------------------------------
// ## 3. Core Logic (Command Functions)
// -----------------------------------------------------------------

function printHelp() {
  console.log(`
Usage:
  bun cli.ts [DAY]                  Run puzzle for DAY of current AoC year
  bun cli.ts [YEAR] [DAY]           Run puzzle for YEAR and DAY
  bun cli.ts [OPTIONS] [COMMAND]

If no command is provided, it will default to 'run'.

Commands:
  run                     Run the puzzle solution for the given day [DEFAULT]
  input                   Download puzzle input for the given day
  copy <ext>              Copies file with given extension from previous day
  submit <part> <answer>  Submit puzzle answer
  prompt                  Download and clean prompt
  list [ext]              List solutions for the year. Can filter by extension
  help                    Print this message

Options:
  -d, --day <DAY>         Puzzle day [default: current AoC day]
  -y, --year <YEAR>       Puzzle year [default: current AoC year]
  -o, --overwrite         Overwrite file if it already exists
  -h, --help              Print this message
`);
}

async function runSolution(options: Options) {
  const { year, day } = options;
  console.log(`🏃 Running solution for Year ${year}, Day ${day}...`);
  const puzzlePath = getPuzzlePath(year, day);

  if (!fs.existsSync(puzzlePath)) {
    console.error(`Error: Path does not exist '${puzzlePath}'`);
    process.exit(1);
  }

  let filename = `day${day}.ts`;
  if (!(await Bun.file(path.join(puzzlePath, filename)).exists())) {
    filename = `day${day}.js`;
    if (!(await Bun.file(path.join(puzzlePath, filename)).exists())) {
      console.error(`Error: Could not find 'day${day}.ts' or 'day${day}.js' in ${puzzlePath}`);
      process.exit(1);
    }
  }

  console.time('⬅️ Finished in');

  const delay = 3000;
  const timeoutId = setTimeout(() => {
    if (proc) proc.kill();
    console.log(`Proc ran over ${delay}ms`);
  }, delay);

  proc = Bun.spawn(['bun', filename], {
    cwd: puzzlePath,
    stdin: 'inherit',
    stdout: 'inherit',
    stderr: 'inherit',
    onExit(_proc, exitCode) {
      if (exitCode !== 0) {
        console.log('Proc exited with code:', exitCode);
      } else {
        console.timeEnd('⬅️ Finished in');
      }
      clearTimeout(timeoutId);
    },
  });
}

async function downloadInput(options: Options, config: Config) {
  const { year, day, overwrite } = options;
  const filePath = path.join(getPuzzlePath(year, day), 'input.txt');

  if (!overwrite && (await Bun.file(filePath).exists())) {
    console.log(`Input already exists: ${filePath} (Use -o to overwrite)`);
    return;
  }

  const url = `https://adventofcode.com/${year}/day/${day}/input`;
  const response = await fetch(url, { headers: getAoCHeaders(config) });

  if (!response.ok) {
    console.error(`Error downloading input: ${response.status} ${response.statusText}`);
    return;
  }

  maybeCreateDirectory(year, day);
  await Bun.write(filePath, response);
  console.log(`Input downloaded to: ${filePath}`);
}

function copyFile(ext: string | undefined, options: Options) {
  const { year, day, overwrite } = options;
  if (!ext) {
    console.error("Error: 'copy' command requires an extension. (e.g., 'ts')");
    return;
  }

  maybeCreateDirectory(year, day);
  const puzzlePath = getPuzzlePath(year, day);
  const currentPath = path.join(puzzlePath, `day${day}.${ext}`);

  if (!overwrite && fs.existsSync(currentPath)) {
    console.log(`File already exists: ${currentPath} (Use -o to overwrite)`);
    return;
  }

  let isComplete = false;
  const findAndCopy = (searchYear: number, searchDay: number) => {
    while (searchDay >= 1) {
      const file = `day${searchDay}.${ext}`;
      const previousPath = path.join(getPuzzlePath(searchYear, searchDay), file);

      if (fs.existsSync(previousPath)) {
        fs.copyFileSync(previousPath, currentPath);
        console.log(`Copied file ${previousPath} to ${currentPath}`);
        isComplete = true;
        return;
      }
      searchDay--;
    }
  };

  findAndCopy(year, day - 1);
  if (!isComplete) {
    findAndCopy(year - 1, 25);
  }

  if (!isComplete) {
    console.log('No previous file to copy from found.');
  }
}

async function submit(
  part: string | undefined,
  answer: string | undefined,
  options: Options,
  config: Config
) {
  const { year, day } = options;
  if (!part || !answer) {
    console.error("Error: 'submit' requires <part> and <answer> arguments.");
    return;
  }

  const url = `https://adventofcode.com/${year}/day/${day}/answer`;
  const body = `level=${part}&answer=${answer}`;
  const headers = {
    ...getAoCHeaders(config),
    'Content-Type': 'application/x-www-form-urlencoded',
  };

  const response = await fetch(url, { method: 'POST', body, headers });
  const result = await response.text();

  try {
    const matches = result.match(/<article>(.*?)<\/article>/s);
    if (matches && matches[1]) {
      const message = matches[1]
        .replace(/<[^>]*>/g, ' ')
        .replace(/\s+/g, ' ')
        .trim();
      console.log(`Submit Response: ${message}`);
    } else {
      console.log('Could not parse response:', result);
    }
  } catch (error) {
    console.error('Error parsing submit response:', error);
  }
}

async function downloadPrompt(options: Options, config: Config): Promise<boolean> {
  const { year, day, overwrite } = options;
  const filePath = path.join(getPuzzlePath(year, day), 'README.md');

  if (!overwrite && fs.existsSync(filePath)) {
    console.log(`Prompt already exists: ${filePath} (Use -o to overwrite)`);
    return false;
  }

  const url = `https://adventofcode.com/${year}/day/${day}`;
  const response = await fetch(url, { headers: getAoCHeaders(config) });

  if (!response.ok) {
    console.error(`Error downloading prompt: ${response.status} ${response.statusText}`);
    return false;
  }

  maybeCreateDirectory(year, day);
  await Bun.write(filePath, response);
  console.log(`Prompt downloaded to: ${filePath}`);
  return true;
}

function cleanPrompt(options: Options) {
  const { year, day } = options;
  const filePath = path.join(getPuzzlePath(year, day), 'README.md');

  if (!fs.existsSync(filePath)) {
    console.error(`Prompt does not exist: ${filePath}`);
    return;
  }

  const file = fs.readFileSync(filePath, 'utf8');
  const lines = file.split('\n');
  let isMain = false;
  const newLines: string[] = [];

  for (const line of lines) {
    if (line.includes('<main>')) {
      isMain = true;
    }
    if (isMain) {
      newLines.push(line);
    }
    if (line.includes('</main>')) {
      isMain = false;
      break;
    }
  }

  fs.writeFileSync(filePath, newLines.join('\n'));
  console.log(`Prompt cleaned: ${filePath}`);
}

async function listFiles(ext: string | undefined, options: Options) {
  const { year } = options;
  const yearPath = path.join(process.cwd(), year.toString());

  if (!fs.existsSync(yearPath)) {
    console.log(`No directory found for year ${year}`);
    return;
  }

  const entries = await fs.promises.readdir(yearPath, { withFileTypes: true });
  const days = entries
    .filter(e => e.isDirectory() && e.name.startsWith('day'))
    .map(e => Number(e.name.replace('day', '')))
    .filter(n => !Number.isNaN(n))
    .sort((a, b) => a - b)
    .map(n => `day${n}`);

  console.log(`Solution files for ${year}:`);
  for (const day of days) {
    const dayPath = path.join(yearPath, day);
    let files = await fs.promises.readdir(dayPath);

    files = files.filter(f => !f.endsWith('.md') && !f.endsWith('.txt') && f !== 'README.md');

    if (ext) {
      files = files.filter(f => f.endsWith(`.${ext}`));
    }

    if (files.length > 0) {
      console.log(`  ${day}: ${files.join(', ')}`);
    }
  }
}

// -----------------------------------------------------------------
// ## 4. Manual Argument Parser
// -----------------------------------------------------------------

function parseArgs(argv: string[]): ParsedArgs {
  const { year: defaultYear, day: defaultDay } = getDefaultAoCDate();
  const options: Options = {
    year: defaultYear,
    day: defaultDay,
    overwrite: false,
    help: false,
  };
  let command: string | null = null;
  const positionalArgs: string[] = [];
  const rawArgs = argv.slice(2);

  for (let i = 0; i < rawArgs.length; i++) {
    const arg = rawArgs[i];

    if (arg.startsWith('-')) {
      switch (arg) {
        case '-h':
        case '--help':
          options.help = true;
          break;
        case '-o':
        case '--overwrite':
          options.overwrite = true;
          break;
        case '-y':
        case '--year':
          if (i + 1 < rawArgs.length && !rawArgs[i + 1].startsWith('-')) {
            const parsed = parseInt(rawArgs[++i], 10);
            if (!Number.isNaN(parsed)) options.year = parsed;
            else console.warn(`Warning: Invalid year '${rawArgs[i]}'`);
          } else {
            console.warn(`Warning: ${arg} flag requires a value.`);
          }
          break;
        case '-d':
        case '--day':
          if (i + 1 < rawArgs.length && !rawArgs[i + 1].startsWith('-')) {
            const parsed = parseInt(rawArgs[++i], 10);
            if (!Number.isNaN(parsed)) options.day = parsed;
            else console.warn(`Warning: Invalid day '${rawArgs[i]}'`);
          } else {
            console.warn(`Warning: ${arg} flag requires a value.`);
          }
          break;
        default:
          if (arg.startsWith('--year=')) {
            const parsed = parseInt(arg.split('=')[1], 10);
            if (!Number.isNaN(parsed)) options.year = parsed;
          } else if (arg.startsWith('--day=')) {
            const parsed = parseInt(arg.split('=')[1], 10);
            if (!Number.isNaN(parsed)) options.day = parsed;
          } else {
            console.warn(`Warning: Unknown option '${arg}'`);
          }
      }
    } else {
      // Allow `bun cli.ts <day>` or `bun cli.ts <year> <day>` without typing `run`
      if (command === null && /^\d+$/.test(arg)) {
        positionalArgs.push(arg);
      } else if (command === null) {
        command = arg;
      } else {
        positionalArgs.push(arg);
      }
    }
  }

  // If only numeric positional args were provided, treat as `run` with [day] or [year, day]
  if (command === null && !options.help) {
    command = 'run';
    if (positionalArgs.length === 1) {
      options.day = parseInt(positionalArgs[0], 10);
    } else if (positionalArgs.length >= 2) {
      options.year = parseInt(positionalArgs[0], 10);
      options.day = parseInt(positionalArgs[1], 10);
    }
  }

  return {
    command: command || 'help',
    options,
    args: positionalArgs,
  };
}

// -----------------------------------------------------------------
// ## 5. Main Execution Router
// -----------------------------------------------------------------

async function main() {
  const { command, options, args } = parseArgs(Bun.argv);

  if (options.help || command === 'help') {
    printHelp();
    return;
  }
  console.log(`Running for year=${options.year} day=${options.day}`);

  switch (command) {
    case 'run':
      await runSolution(options);
      break;
    case 'input': {
      const config = await loadConfig();
      await downloadInput(options, config);
      break;
    }
    case 'copy':
      copyFile(args[0], options);
      break;
    case 'submit': {
      const config = await loadConfig();
      await submit(args[0], args[1], options, config);
      break;
    }
    case 'prompt': {
      const config = await loadConfig();
      const downloaded = await downloadPrompt(options, config);
      if (downloaded) cleanPrompt(options);
      break;
    }
    case 'list':
      await listFiles(args[0], options);
      break;
    default:
      console.error(`Error: Unknown command '${command}'`);
      printHelp();
  }
}

main().catch(err => {
  console.error('Script failed:', err);
  process.exit(1);
});
