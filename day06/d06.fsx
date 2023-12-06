let srcOld =
    """Time:      7  15   30
Distance:  9  40  200"""

let src = System.IO.File.ReadAllText("./day06/src06.txt")

let rows = src.Split("\n")

let times =
    (rows[0].Split(":")[1]).Split(" ")
    |> List.ofArray
    |> List.filter (fun s -> not (s = ""))
    |> List.map System.Int64.Parse

let distances =
    (rows[1].Split(":")[1]).Split(" ")
    |> List.ofArray
    |> List.filter (fun s -> not (s = ""))
    |> List.map System.Int64.Parse

let singleTime = System.Int64.Parse(rows[0].Replace(" ", "").Split(":")[1])
let singleDistance = System.Int64.Parse(rows[1].Replace(" ", "").Split(":")[1])

let races = List.zip times distances
let singleRace = (singleTime, singleDistance)

let generateResults (race: int64 * int64) =
    let results = [ 1L .. (fst race) - 1L ]

    results
    |> List.map (fun s -> (s, (fst race - s) * s))
    |> List.filter (fun (s, d) -> d > snd race)

let results =
    races |> List.map generateResults |> List.map List.length |> List.reduce (*)

let result = generateResults singleRace |> List.length
