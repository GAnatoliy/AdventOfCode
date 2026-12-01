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
    
let rec traverse (grid: _ array2d) current dir dest path straightSteps  =
    let i, j = current
    match straightSteps < 3 with 
    | false -> [[]]
    | true ->
        match current = dest with 
        | true -> [(i, j, dir, grid[i, j])::path]
        | false -> 
            match getNextTiles grid current dir with
            | [] -> [[]]
            | tiles -> 
                tiles |> List.filter (fun (i', j', _) -> path |> List.exists (fun (i'', j'', _, _) -> i' = i'' && j' = j'') |> not)
                    |> List.map (fun (i, j, d) -> traverse grid (i, j) d dest ((i, j, dir, grid[i, j])::path) (if dir = d then straightSteps + 1 else 1)) |> List.collect id

let rec greed (grid: _ array2d) current dir dest path straightSteps = 
    let i, j = current
    let id, jd = dest
    
    let nextTiles = getNextTiles grid current dir
                    |> List.filter (fun (i', j', _) -> path |> List.exists (fun (i'', j'', _, _) -> i' = i'' && j' = j'') |> not)
    match nextTiles with 
    | [] -> 
        // Can't find dest. (need to validate on output)
        (i, j, dir, grid[i, j])::path
    | tiles -> 
        match tiles |> List.tryFind (fun (i', j', _ ) -> id = i' && jd = j') with 
        | Some (i', j', d') -> ((i, j, dir, grid[i, j])::(i', j', d', grid[i', j'])::path)
        | None -> 
            let (i', j', d')  = tiles |> List.minBy (fun (i', j', _) -> grid[i', j'])
            greed grid (i', j') d' dest ((i, j, dir, grid[i, j])::path) 0
                
                    
let draw (grid: char array2d) path = 
    path |> List.iter (fun (i, j, d, _) -> grid[i, j] <- match d with |N -> '^' |S -> 'v' | E -> '>' | W -> '<')
    
let main() =
    let input = 17 |> Utils.Core.readInputLines (Path.GetDirectoryName(Util.CurrentQueryPath)) 
    //let grid = input |> List.map List.ofSeq |> array2D |> Dump 
    //
    //let path, hSum = 
    //    traverse grid (0, 0) E (2, 2) [] 0 
    //        |> List.filter (fun x -> x <> [])
    //        |> List.map (fun path -> (path, path |> List.map (fun (_, _, _, h) -> h |> string |> int) |> List.sum))
    //        |> List.minBy (fun (_, h) -> h)
    //                    
    //draw grid path 
    //grid |> Dump |> ignore
    //hSum |> Dump |> ignore         
    //----------
    let grid = input |> List.map List.ofSeq |> array2D |> Dump 
    let startH = grid[0, 0]  |> string |> int
    let path = greed grid (0, 0) E (12, 12) [] 0 
    draw grid path 
    grid |> Dump |> ignore
    let h = path |> List.sumBy (fun (_, _, _, h) -> h |> string |> int) 
    h - startH |> Dump
main()