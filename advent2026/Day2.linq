<Query Kind="Program">
  <Namespace>Xunit</Namespace>
</Query>

#load "xunit"

#load "Core.linq"

const string WAYPOINT_PART = "roygbv";
public IEnumerable<char> Waypoints() { 
	while (true) foreach (char w in WAYPOINT_PART) yield return w;
}

public string Rearrange(string program) {
	const string ORDER = "rvbgyo";
	return string.Concat(program.OrderBy(c => ORDER.IndexOf(c))); 
}

public int Run(string program)
{
	if (string.Concat(program.Except(WAYPOINT_PART)) is { Length: > 0 } invalid) throw new ArgumentException($"Unknown waypoints: '{invalid}'", nameof(program));
		
	using var waypoints = Waypoints().Skip(1).GetEnumerator();
	var index = 0;
	
	foreach (var next in program) do index++; while (waypoints.MoveNext() && waypoints.Current != next);
	
	return index;
}

void Main()
{
	Run(Rearrange(Core.ReadInputLines(2)[0])).Dump();
}

#region private::Tests

[Fact]
void TestRun()
{
	Assert.Equal(11, Run("roygbv"));
	Assert.Equal(16, Run("obbvb"));
	Assert.Equal(30, Run("vbgyor"));
	Assert.Equal(35, Run("vvvvvv"));
}

[Fact]
void TestRearrange()
{
	Assert.Equal("rrbbyy", Rearrange("rybryb"));
	Assert.Equal("rvvvbg", Rearrange("vrvbvg"));
}

[Fact]
void TestRunRearranged() 
{
	Assert.Equal(32, Run(Rearrange("rybryb")));
	Assert.Equal(33, Run(Rearrange("vrvbvg")));
	Assert.Equal(55, Run(Rearrange("groovyyoyo")));
	Assert.Equal(103, Run(Rearrange("roygbvroygbvroygbv")));
}

#endregion