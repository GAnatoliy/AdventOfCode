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
	return string.Concat(program.ToArray().Order(Comparer<char>.Create((a, b) => ORDER.IndexOf(a).CompareTo(ORDER.IndexOf(b))))); 
}

public int Run(string program) {
	var index = 0;
	var waypoints = Waypoints().GetEnumerator();
	waypoints.MoveNext();
	foreach (var next in program.ToArray())
	{
		while (waypoints.MoveNext())
		{
			var w = waypoints.Current;
			index++;
			if (w == next) break;
		}
	}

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