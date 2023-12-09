let srcOld =
    """0 3 6 9 12 15
1 3 6 10 15 21
10 13 16 21 30 45"""

let src = System.IO.File.ReadAllText("./day09/src09.txt")

let originals =
    src.Split("\n")
    |> List.ofArray
    |> List.map (fun r -> r.Split(" ") |> List.ofArray |> List.map System.Int32.Parse)

let getNext (l: int list) =
    let mutable differences = [ l ]

    let mutable diff = []
    let mutable last = 0

    while differences[last] |> List.forall (fun x -> x = 0) |> not do

        for i = 1 to differences[last].Length - 1 do
            diff <- diff @ [ differences[last][i] - differences[last][i - 1] ]

        differences <- differences @ [ diff ]
        last <- last + 1
        diff <- []

    let mutable modifiedDifferences = []

    for i = differences.Length - 1 downto 0 do
        if differences[i] |> List.forall (fun x -> x = 0) then
            modifiedDifferences <- modifiedDifferences @ [ differences[i] @ [ 0 ] ]
        else
            let dest = modifiedDifferences |> List.last |> List.last
            let number = (differences[i] |> List.last) + dest
            modifiedDifferences <- modifiedDifferences @ [ differences[i] @ [ number ] ]

    modifiedDifferences |> List.map (fun m -> m |> List.last)

let getPrev (l: int list) =
    let mutable differences = [ l ]

    let mutable diff = []
    let mutable last = 0

    while differences[last] |> List.forall (fun x -> x = 0) |> not do

        for i = 1 to differences[last].Length - 1 do
            diff <- diff @ [ differences[last][i] - differences[last][i - 1] ]

        differences <- differences @ [ diff ]
        last <- last + 1
        diff <- []

    let mutable modifiedDifferences = []

    for i = differences.Length - 1 downto 0 do
        if differences[i] |> List.forall (fun x -> x = 0) then
            modifiedDifferences <- modifiedDifferences @ [ [ 0 ] @ differences[i] ]
        else
            let dest = modifiedDifferences |> List.last |> List.head
            let number = (differences[i] |> List.head) - dest
            modifiedDifferences <- modifiedDifferences @ [ [ number ] @ differences[i] ]

    modifiedDifferences |> List.map (fun m -> m |> List.head)

let res =
    originals |> List.map getNext |> List.map (fun x -> x |> List.last) |> List.sum

let res2 =
    originals |> List.map getPrev |> List.map (fun x -> x |> List.last) |> List.sum
