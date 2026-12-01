<Query Kind="Program" />


public static class Core 
{ 
	public static IReadOnlyList<string> ReadInputLines(string root, int day) {
		var path = $"{root}\\input\\{day}.txt";
		return System.IO.File.ReadLines(path).ToList();
	}
}

public static class PipeExt
{
	public static TOut Then<TIn, TOut>(this TIn x, Func<TIn, TOut> f) => f(x);
}

void MainV1()
{
	var inputLines = Core.ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, 1);
	var inventory = new Dictionary<string, int>();
	
	inputLines.ToList().ForEach(l => inventory[l] = inventory.ContainsKey(l) ? ++inventory[l]: 1);
	
	static IOrderedEnumerable<KeyValuePair<string, int>> Order(Dictionary<string, int> inventory, bool asc) => asc ? inventory.OrderBy(kv => kv.Value): inventory.OrderByDescending(kv => kv.Value);
	static int Multiply(IOrderedEnumerable<KeyValuePair<string, int>> inventory) => inventory.Take(3).Select(kv => int.Parse(kv.Key)).Aggregate((acc, v) => acc * v);
	
	Multiply(Order(inventory, false)).Dump();
	Multiply(Order(inventory, true)).Dump();
}

void MainV2() {
	var inputLines = Core.ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, 1);
	var ordered = inputLines
					.Select(int.Parse)
					.CountBy(_ => _)
					.OrderByDescending(kv => kv.Value)
					.Select(kv => kv.Key);
	ordered.Take(3).Aggregate((acc, v) => acc * v).Dump();
	ordered.TakeLast(3).Aggregate((acc, v) => acc * v).Dump();
	
}

void Main()
{
	Core.ReadInputLines(Path.GetDirectoryName(Util.CurrentQueryPath)!, 1)
		.Select(int.Parse)
		.CountBy(_ => _)
		.OrderByDescending(kv => kv.Value)
		.Select(kv => kv.Key)
		.Then(il => new {
			First = il.Take(3).Aggregate((acc, v) => acc * v),
			Last = il.TakeLast(3).Aggregate((acc, v) => acc * v)
		})
		.Dump();
}

