<Query Kind="Program">
  <Namespace>Xunit</Namespace>
</Query>

#load "xunit"

#load "Core.linq"

const char TREE = '#';

public int CalculateSquaresWithoutRotation(Grid grid) {
	if (grid.Cols != grid.Rows) throw new ArgumentException("Input should be square");
	if (grid.Cols < 2) throw new ArgumentException("Minimum square size should be 2");

	int n = 0;
	for (var s = 2; s <= grid.Cols; ++s)
		for (var r = 0; r <= grid.Rows - s; ++r)
			for (var c = 0; c <= grid.Cols - s; ++c)
				if (grid[new Point(r, c)] == TREE && grid[new Point(r, c + s - 1)] == TREE && grid[new Point(r + s - 1, c)] == TREE && grid[new Point(r + s - 1, c + s - 1)] == TREE) n++;  
				
	return n;
}

public int CalculateSquaresWithRotation(Grid grid)
{
	if (grid.Cols != grid.Rows) throw new ArgumentException("Input should be square");
	if (grid.Cols < 2) throw new ArgumentException("Minimum square size should be 2");

	int n = 0;
	for (var s = 1; s < grid.Cols; ++s)
		for (var r = 0; r < grid.Rows - s; ++r)
			for (var c = 0; c < grid.Cols - s; ++c)
				for (var rot = 0; rot < s; ++rot)
					if (new Point[] { new (r, c + rot), new (r + rot, c + s), new (r + s, c + s - rot), new (r + s - rot, c)}.All(p => grid[p] == TREE)) n++;
				
	return n;
}

void Main() {
	var grid = new Grid(Core.ReadInputLines(3));
	CalculateSquaresWithRotation(grid).Dump();
}

#region private::Tests

[Theory]
[InlineData(1, "3_t1")]
[InlineData(1, "3_t2")]
[InlineData(1, "3_t3")]
[InlineData(1, "3_t4")]
[InlineData(2, "3_t5")]
[InlineData(2, "3_t6")]
[InlineData(2, "3_t7")]
[InlineData(2, "3_t8")]
[InlineData(5, "3_t9")]
[InlineData(30, "3_t10")]
void TestCalculateSquaresWithoutRotation(int expected, string fileName)
{
	Assert.Equal(expected, CalculateSquaresWithoutRotation(new Grid(Core.ReadInputLines(fileName))));
}

[Theory]
[InlineData(1, "3_t11")]
[InlineData(1, "3_t12")]
[InlineData(1, "3_t13")]
[InlineData(1, "3_t14")]
[InlineData(6, "3_t15")]
[InlineData(6, "3_t16")]
[InlineData(5, "3_t17")]
[InlineData(196, "3_t18")]
void TestCalculateSquaresWithRotation(int expected, string fileName)
{
	Assert.Equal(expected, CalculateSquaresWithRotation(new Grid(Core.ReadInputLines(fileName))));
}

#endregion