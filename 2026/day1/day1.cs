#!/usr/bin/dotnet run

string input = GetInput();

// input = @"
// 57
// 57
// 55
// 57
// 76
// 78
// 57
// 45
// 43
// 78
// 43
// 76
// 43
// 78
// 57
// 45
// 57
// 76
// 43
// 43
// 76";

Console.WriteLine("part1: " + Part1(input));
Console.WriteLine("part2: " + Part2(input));

int Part1(string input)
{
  string[] lines = input.Trim().Split("\n");
  var ids = lines.Select(str => Int32.Parse(str)).ToList();  
  var sortedCounts = ids
    .GroupBy(n => n)
    .Select(g => new { Item = g.Key, Count = g.Count() })
    .OrderByDescending(x => x.Count)
    .ToList();
  // foreach (var entry in sortedCounts)
  // {
  //   Console.WriteLine($"{entry.Item}: {entry.Count}");
  // }
  return sortedCounts.Take(3).Aggregate(1, (acc, x) => acc * x.Item);
}

int Part2(string input)
{
  string[] lines = input.Trim().Split("\n");
  var ids = lines.Select(str => Int32.Parse(str)).ToList();  
  var sortedCounts = ids
    .GroupBy(n => n)
    .Select(g => new { Item = g.Key, Count = g.Count() })
    .OrderBy(x => x.Count)
    .ToList();
  return sortedCounts.Take(3).Aggregate(1, (acc, x) => acc * x.Item);
}

string GetInput()
{
  // Console.WriteLine("source: " + AppContext.GetData("EntryPointFilePath"));

  string inputPath = Path.Join(System.Environment.CurrentDirectory, "input.txt");
  string input = File.Exists(inputPath) ? System.IO.File.ReadAllText(inputPath) : "";
  return input;
}
