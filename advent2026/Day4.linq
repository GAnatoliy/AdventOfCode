<Query Kind="Program">
  <Namespace>Xunit</Namespace>
</Query>

#load "xunit"

#load "Core.linq"

public int CalculateMinInstructions(string barcode) {
	return Enumerable
		.Range(1, barcode.Length)
		.First(s => barcode
					 .Chunk(s)
					 .SelectMany(c => c.Select((c, i) => (c, i)))
					 .Where(kv => kv.c != '?')
					 .GroupBy(kv => kv.i, kv => kv.c)
					 .All(g => g.Distinct().Count() == 1));
}

public int CalculateTotalMinInstructions(IReadOnlyList<string> barcodes) {
	return barcodes.Sum(CalculateMinInstructions); 
}

void Main()
{
	CalculateTotalMinInstructions(Core.ReadInputLines(4)).Dump();
	CalculateTotalMinInstructions(new List<string>() { string.Concat(Core.ReadInputLines(4)) }).Dump();
}

[Theory]
[InlineData(3, "rgbrgbrgbr")]
[InlineData(5, "o??v???y")]
[InlineData(4, "??bg?v??")]
[InlineData(1, "??b?????")]
[InlineData(1, "???")]
void TestCalculateMinInstructions(int expected, string barcode) {
	Assert.Equal(expected, CalculateMinInstructions(barcode));
}