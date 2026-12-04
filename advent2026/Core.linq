<Query Kind="Program" />

public static class Core
{
	public static IReadOnlyList<string> ReadInputLines(string root, string day)
	{
		var path = $"{root}\\input\\{day}.txt";
		return System.IO.File.ReadLines(path).ToList();
	}

	public static IReadOnlyList<string> ReadInputLines(int day)
	{
		return ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, day.ToString());
	}
	
	public static IReadOnlyList<string> ReadInputLines(string fileName) {
		return ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, fileName);
	}
}

public readonly record struct Point(int Row, int Col)
{
	public static Point operator +(Point a, Point b) => new(a.Row + b.Row, a.Col + b.Col);

	public static readonly Point Up = new(-1, 0), Down = new(1, 0),
								 Left = new(0, -1), Right = new(0, 1),
								 UpLeft = new(-1, -1), UpRight = new Point(-1, 1),
								 DownLeft = new(1, -1), DownRight = new(1, 1);
	public static readonly Point[] Dirs4 = { Up, Right, Down, Left };
	public static readonly Point[] Dirs8 = { UpLeft, Up, UpRight, Left, Right, DownLeft, Down, DownRight };
}

public class Grid
{
	private readonly char[][] _cells;
	public int Rows { get; }
	public int Cols { get; }

	public Grid(IEnumerable<string> lines)
	{
		_cells = lines.Where(l => l.Length > 0).Select(l => l.ToCharArray()).ToArray();
		Rows = _cells.Length;
		Cols = Rows > 0 ? _cells[0].Length : 0;
	}

	public bool InBounds(Point p) => p.Row >= 0 && p.Row < Rows && p.Col >= 0 && p.Col < Cols;

	public char this[Point p]
	{
		get => _cells[p.Row][p.Col];
		set => _cells[p.Row][p.Col] = value;
	}

	public override string ToString() => string.Join('\n', _cells.Select(r => new string(r)));
}