<Query Kind="FSharpProgram">
  <Reference Relative="Utils.dll">C:\Users\GAnat\OneDrive\Workspace\LinqPadQueries\AdventOfCode\advent2023\Utils.dll</Reference>
</Query>

let getNextTiles (i, j) = [(i - 1, j); (i + 1, j); (i, j + 1); (i, j - 1)] 
let isNotRock (map: char array2d) (i, j) =  map[i, j] <> '#' 
let rec traverse (memo: Dictionary<_, _>) map step tiles = 
    match step with 
    | 0 -> tiles 
    | s -> 
        tiles |> List.map (
            fun (i, j) -> 
                match memo.ContainsKey (i, j, s - 1) with 
                | true -> memo[(i, j, s - 1)]
                | false -> 
                    let rez = 
                        (i, j) |> getNextTiles 
                        |> List.filter (Utils.Array2D.isWithinArrayTuple map)
                        |> List.filter (isNotRock map)
                        |> traverse memo map (s - 1)
                    memo.[(i, j, s - 1)] <- rez
                    rez) 
        |> List.collect id |> List.distinct
    
type Map = (char * bool) array2d
type MapWithStat = {
    Map: Map
}

let updateStat map (i, j) = 
    
let rec scan (map: MapWithStat) steps tile = 
	let (i, j) = tile
	match map.Map[i, j] with 
	| _, true -> ()
	| c, false -> 
		map.Map[i,j] <- (c, true)
        
		match steps with 
		| 0 -> ()
		| s -> 
			getNextTiles tile 
			|> List.filter (Utils.Array2D.isWithinArrayTuple map.Map)
			|> List.filter (fun (i', j') -> map.Map[i', j'] |> fst <> '#')
			|> List.map (fun t -> scan map (s - 1) t)
            |> ignore
			
let main() = 
    let input = 21 |> Utils.Core.readInputLines (Path.GetDirectoryName(Util.CurrentQueryPath)) 
    let map = input |> List.map List.ofSeq |> array2D 
    
    let startPosition = map |> Utils.Array2D.tryFind 'S' |> Option.get
    
    // let memo = new Dictionary<int * int * int, (int * int) list>()
    // traverse memo map 64 [startPosition] |> List.length |> Dump |> ignore
	
    let mapWithStat = { Map = map |> Array2D.map (fun c -> (c, false)) }
	scan mapWithStat 128 startPosition |> Dump
    mapWithStat |> Dump 

main()