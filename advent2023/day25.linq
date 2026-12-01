<Query Kind="FSharpProgram">
  <Reference Relative="Utils.dll">C:\Users\GAnat\OneDrive\Workspace\LinqPadQueries\AdventOfCode\advent2023\Utils.dll</Reference>
  <NuGetReference>QuikGraph</NuGetReference>
  <NuGetReference>QuikGraph.Graphviz</NuGetReference>
  <Namespace>QuikGraph</Namespace>
</Query>

let buildGraph diagram = 
    let addEdge (graph: UndirectedGraph<_, _>) v1 v2 = graph.AddVerticesAndEdge(new SEdge<string>(v1, v2)) |> ignore
        
    let addRow (graph: UndirectedGraph<_, _>) (row:string) = 
        let v::vsStr::_ = row.Split(":") |> List.ofSeq
        vsStr.Trim(' ').Split(" ") |> Seq.iter (fun v' -> addEdge graph v v')
        
    let graph = new QuikGraph.UndirectedGraph<string, SEdge<string>>();
    diagram |> List.map (addRow graph) |> ignore
    graph
    
    
let removeEdge (graph: UndirectedGraph<_, _>) v1 v2 = graph.RemoveEdge(new SEdge<string>(v1, v2))

let displayGraph (graph: UndirectedGraph<_, _>) = 
    let graphviz = new Graphviz.GraphvizAlgorithm<string, SEdge<string>>(graph)
    graphviz.FormatVertex.Add(fun  (e: Graphviz.FormatVertexEventArgs<string>) -> e.VertexFormat.Label <- e.Vertex)
    graphviz.FormatEdge.Add(fun  (e: Graphviz.FormatEdgeEventArgs<string, SEdge<string>>) -> e.EdgeFormat.Label.Value <- $"{e.Edge.Source} - {e.Edge.Target}")
    graphviz.Generate(new Graphviz.FileDotEngine(), "c://Temp//day25"); |> ignore
    
let contractEdge (graph: UndirectedGraph<_, _>) v1 v2 = 
    let cv = $"{v1}, {v2}" |> Dump
    graph.AddVertex(cv) |> ignore
    graph.RemoveEdge(new SEdge<string>(v1, v2)) |> ignore
    graph.AdjacentEdges (v1) |> List.ofSeq |> List.iter (fun e -> graph.AddEdge(new SEdge<string>(cv, if e.Target <> v1 then e.Target else e.Source)) |> Dump |> ignore)
    graph.AdjacentEdges (v2) |> List.ofSeq |> List.iter (fun e -> graph.AddEdge(new SEdge<string>(cv, if e.Target <> v2 then e.Target else e.Source)) |> Dump |> ignore)
    // graph.AdjacentVertices (v1) |> Seq.iter (fun v -> graph.AddEdge(new SEdge<string>(v, cv)) |> Dump |> ignore)
    // graph.AdjacentVertices (v2) |> Seq.iter (fun v -> graph.AddEdge(new SEdge<string>(v, cv)) |> Dump |> ignore)
    graph.RemoveVertex(v1) |> ignore
    graph.RemoveVertex(v2) |> ignore
    graph.RemoveEdge(new SEdge<string>(cv, cv)) |> ignore
    graph |> displayGraph

let contract (graph: UndirectedGraph<_, _>) = 
    while graph.Vertices.Count () > 2 do
        let edges = graph.Edges |> List.ofSeq
        let edge = edges[0]
        contractEdge graph edge.Source edge.Target 

// Karger's algorithm
let minCut () =
    ()

let main() = 
    let input = 25 |> Utils.Core.readInputLines (Path.GetDirectoryName(Util.CurrentQueryPath))
    let graph = input |> buildGraph //|> Dump
    //contractEdge graph "hfx" "pzl"
    //graph.AddEdge(new SEdge<string>("jqt", "rhn"))
    //graph.AddEdge(new SEdge<string>("jqt", "rhn"))
    graph |> Dump
    graph |> contract
    graph |> Dump
    displayGraph graph 
    ()
    
main()