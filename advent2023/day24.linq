<Query Kind="FSharpProgram">
  <Reference Relative="Utils.dll">C:\Users\Anatoliy\OneDrive\Workspace\LinqPadQueries\AdventOfCode\advent2023\Utils.dll</Reference>
</Query>

type Vector2d = {
    x: double
    y: double
}

type Ray = {
    Pos: Vector2d
    Dir: Vector2d
}

type Bbox = {
    UpperLeft: Vector2d 
    BottomRight: Vector2d
}

let getRaysIntersection r1 r2 = 
    let dx = r2.Pos.x - r1.Pos.x
    let dy = r2.Pos.y - r1.Pos.y
    let det = r2.Dir.x * r1.Dir.y - r2.Dir.y * r1.Dir.x
    match det = 0 with
    | true -> None 
    | false -> 
        let u = (dy * r2.Dir.x - dx * r2.Dir.y) / det
        let v = (dy * r1.Dir.x - dx * r1.Dir.y) / det
        match u > 0 && v > 0 with 
        | false -> None 
        | true -> Some { x = r1.Pos.x + r1.Dir.x * u; y = r1.Pos.y + r1.Dir.y * u }

let isWithinBbox (bbox:Bbox) (v:Vector2d) = 
    bbox.UpperLeft.x <= v.x && v.x <= bbox.BottomRight.x && bbox.BottomRight.y <= v.y && v.y <= bbox.UpperLeft.y 

let parseRay (rayStr: string) = 
    let parseCoords (str: string) = str.Split(",") |> Seq.map (fun (c:string) -> c.Trim(' ') |> double) |> List.ofSeq
    let posStr::dirStr::_ = rayStr.Split("@") |> Seq.map parseCoords |> List.ofSeq
    { Pos = { x = posStr[0]; y = posStr[1] }; Dir = { x = dirStr[0]; y = dirStr[1] } }

let main() = 
    let input = 24 |> Utils.Core.readInputLines (Path.GetDirectoryName(Util.CurrentQueryPath)) 
    let rays = input |> List.map parseRay 
    
    // let bbox = { UpperLeft = { x = 7; y = 27 }; BottomRight = { x = 27; y = 7 } }
    let bbox = { UpperLeft = { x = 200000000000000.0; y = 400000000000000.0 }; BottomRight = { x = 400000000000000.0; y = 200000000000000.0 } }
    Utils.List.combinations [] 2 rays 
        |> Seq.map (fun rs -> getRaysIntersection rs[0] rs[1]) 
        |> Seq.filter Option.isSome
        |> Seq.map Option.get 
        |> Seq.filter (isWithinBbox bbox)
        |> Seq.length 
        |> Dump |> ignore
        
    
main () 
