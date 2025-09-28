import Aoc.Lib.Algorithm
import Aoc.Lib.IO
import Std.Data.HashSet


def parseInput (ls : List String) : List String × Std.HashSet (String × String) :=
  let edges := ls.filterMap fun line =>
    let parts := line.split (· == '-')
    match parts with
    | [a, b] => some (a.trim, b.trim)
    | _ => none

  let vertices := (edges.flatMap fun (a, b) => [a, b]).eraseDups

  let edgeSet := edges.foldl (fun acc (a, b) =>
    acc.insert (a, b) |>.insert (b, a)
  ) (Std.HashSet.emptyWithCapacity 100)

  (vertices, edgeSet)

def areConnected (edgeSet : Std.HashSet (String × String)) (v1 v2 : String) : Bool :=
  edgeSet.contains (v1, v2)

def main (args : List String) : IO UInt32 := do
  match args with
  | [filename] =>
    let content ← IO.FS.readFile filename
    let ls := IO.lines content
    let (vertices, edgeSet) := parseInput ls

    let (t_vertices, other_vertices) := vertices.partition (fun v => v.startsWith "t")

    let mut triangles : List (String × String × String) := []

    for t_vertex in t_vertices do
      for i in List.range other_vertices.length do
        for j in List.range other_vertices.length do
          if i < j then
            let v1 := other_vertices[i]!
            let v2 := other_vertices[j]!

            let edge1 := areConnected edgeSet t_vertex v1
            let edge2 := areConnected edgeSet t_vertex v2
            let edge3 := areConnected edgeSet v1 v2

            if edge1 && edge2 && edge3 then
              triangles := (t_vertex, v1, v2) :: triangles

    for i in List.range t_vertices.length do
      for j in List.range t_vertices.length do
        if i < j then
          let t1 := t_vertices[i]!
          let t2 := t_vertices[j]!
          for other_vertex in other_vertices do
            let edge1 := areConnected edgeSet t1 t2
            let edge2 := areConnected edgeSet t1 other_vertex
            let edge3 := areConnected edgeSet t2 other_vertex

            if edge1 && edge2 && edge3 then
              triangles := (t1, t2, other_vertex) :: triangles

    for i in List.range t_vertices.length do
      for j in List.range t_vertices.length do
        for k in List.range t_vertices.length do
          if i < j && j < k then
            let t1 := t_vertices[i]!
            let t2 := t_vertices[j]!
            let t3 := t_vertices[k]!

            let edge1 := areConnected edgeSet t1 t2
            let edge2 := areConnected edgeSet t1 t3
            let edge3 := areConnected edgeSet t2 t3

            if edge1 && edge2 && edge3 then
              triangles := (t1, t2, t3) :: triangles

    IO.println s!"Result_1={triangles.length}"

    let triangleAnalysis := triangles.map fun (v1, v2, v3) =>
      let connectedToAll := vertices.filter fun vertex =>
        vertex != v1 && vertex != v2 && vertex != v3 &&
        areConnected edgeSet vertex v1 && areConnected edgeSet vertex v2 && areConnected edgeSet vertex v3
      ((v1, v2, v3), connectedToAll, connectedToAll.length)

    let sortedTriangles := triangleAnalysis.mergeSort fun (_, _, count1) (_, _, count2) => count1 > count2

    for triangle in sortedTriangles do
      let ((v1, v2, v3), connectedVertices, _) := triangle
      let subgraphVertices := [v1, v2, v3] ++ connectedVertices
      let subgraphSize := subgraphVertices.length
      let maxEdges := subgraphSize * (subgraphSize - 1) / 2

      let mut actualEdges := 0
      for vi in subgraphVertices do
        for vj in subgraphVertices do
          if vi < vj && areConnected edgeSet vi vj then
            actualEdges := actualEdges + 1

      let missingEdges := maxEdges - actualEdges

      if missingEdges == 0 then
        let sortedVertices := subgraphVertices.mergeSort (· < ·)
        let commaSeparated := String.intercalate "," sortedVertices
        IO.println s!"Result_2={commaSeparated}"
        break

    return 0
  | _ =>
    IO.eprintln "Usage: day23 <input-file-path>"
    return 1
