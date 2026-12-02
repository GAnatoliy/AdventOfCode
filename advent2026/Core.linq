<Query Kind="Program" />

public static class Core
{
	public static IReadOnlyList<string> ReadInputLines(string root, int day)
	{
		var path = $"{root}\\input\\{day}.txt";
		return System.IO.File.ReadLines(path).ToList();
	}
	
	public static IReadOnlyList<string> ReadInputLines(int day) 
	{
		return ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, day);	
	}
}

