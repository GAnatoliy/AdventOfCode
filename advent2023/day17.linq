<Query Kind="FSharpProgram">
  <Reference Relative="Utils.dll">C:\Users\Anatoliy\OneDrive\Workspace\LinqPadQueries\AdventOfCode\advent2023\Utils.dll</Reference>
</Query>

type Direction = |N | E | S | W

let isOutOfGrid (grid: _ array2d) (i, j, _) = i < 0 || i > (grid |> Array2D.length1) - 1 || j < 0 || j > (grid |> Array2D.length2) - 1
let getOpposite d = match d with |N -> S |S -> N |W -> E| E -> W

let getNextTiles (grid: _ array2d) c d = 
    let i, j = c
    [(i - 1, j, N); (i + 1, j, S); (i, j - 1, W); (i, j + 1, E)] 
        |> List.filter (fun (i', j', d') -> d' <> getOpposite d && not (isOutOfGrid grid (i', j', d'))) 
    
let test = Array2D.create 13 13 0 
let mutable totalCalls = 0
let rec traverse (grid: _ array2d) current dir dest path straightSteps  =
    let i, j = current
    test[i, j] <- test[i, j] + 1
    totalCalls <- totalCalls + 1
    if totalCalls % 100 = 0 then 
        $"{totalCalls}" |> Dump |> ignore    
    match straightSteps < 3 with 
    | false -> [[]]
    | true ->
        match current = dest with 
        | true -> 
            [(i, j, dir, grid[i, j])::path]
        | false -> 
            match getNextTiles grid current dir with
            | [] -> [[]]
            | tiles -> 
                tiles |> List.filter (fun (i', j', _) -> path |> List.exists (fun (i'', j'', _, _) -> i' = i'' && j' = j'') |> not)
                    |> List.map (fun (i', j', d') -> traverse grid (i', j') d' dest ((i, j, dir, grid[i, j])::path) (if dir = d' then straightSteps + 1 else 1)) |> List.collect id

let save (memo: Dictionary<_, _>) i j (path: (int * int * Direction * char) list) = 
    memo.[(i, j, 0)] <- path
    path
    
let rec traverse1 (memo: Dictionary<_, _>) (grid: char array2d) current d dest path straightSteps = 
    let i, j = current 
    match memo.ContainsKey (i, j, 0) with 
    | true -> memo[(i, j, 0)]
    | false -> 
        match straightSteps < 3 with 
        | false -> save memo i j []
        | true ->
            match current = dest with 
            | true -> save memo i j [(i, j, d, grid[i, j])] 
            | false -> 
                let inline notProcessed tiles = tiles |> List.filter (fun (i', j', _) -> path |> List.exists (fun (i'', j'', _, _) -> i' = i'' && j' = j'') |> not)
                let nextTiles = getNextTiles grid current d |> notProcessed
                match nextTiles with
                | [] -> save memo i j []
                | tiles -> 
                    let paths = tiles |> List.map (fun (i', j', d') -> 
                        traverse1 memo grid (i', j') d' dest ((i, j, d, grid[i, j])::path) (if d = d' then straightSteps + 1 else 1)) |> List.filter (fun l -> l <> [])
                    match paths with 
                    | [] -> save memo i j []
                    | ps -> 
                        let shortPath = ps |> List.minBy (fun sp -> sp |> List.map (fun (_, _, _, h) -> h |> string |> int) |> List.sum) 
                        save memo i j ((i, j, d, grid[i, j])::shortPath)
                    

let draw (grid: char array2d) path = 
    path |> List.iter (fun (i, j, d, _) -> grid[i, j] <- '.')
    
let main() =
    let input = 17 |> Utils.Core.readInputLines (Path.GetDirectoryName(Util.CurrentQueryPath)) 
    //let grid = input |> List.map List.ofSeq |> array2D |> Dump 
    //
    //let path, hSum = 
    //    traverse grid (0, 0) E (4, 4) [] 0 
    //        |> List.filter (fun x -> x <> [])
    //        |> List.map (fun path -> (path, path |> List.map (fun (_, _, _, h) -> h |> string |> int) |> List.sum))
    //        |> List.minBy (fun (_, h) -> h)
    //                    
    //test |> Dump |> ignore
    //hSum |> Dump |> ignore         
    //draw grid path 
    //
    //grid |> Dump |> ignore
    
    "--------------" |> Dump |> ignore
    let grid = input |> List.map List.ofSeq |> array2D |> Dump 
    let memo = new Dictionary<int * int * int, (int * int * Direction * char) list>()
    
    let path = traverse1 memo grid (0, 0) E (12, 12) [] 0
    path |> List.map (fun (_, _, _, h) -> h |> string |> int) |> List.sum |> Dump |> ignore 
    draw grid path
    grid |> Dump |> ignore
    
    
main()