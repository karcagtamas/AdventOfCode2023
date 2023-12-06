let srcOld =
    """seeds: 79 14 55 13

seed-to-soil map:
50 98 2
52 50 48

soil-to-fertilizer map:
0 15 37
37 52 2
39 0 15

fertilizer-to-water map:
49 53 8
0 11 42
42 0 7
57 7 4

water-to-light map:
88 18 7
18 25 70

light-to-temperature map:
45 77 23
81 45 19
68 64 13

temperature-to-humidity map:
0 69 1
1 0 69

humidity-to-location map:
60 56 37
56 93 4"""

let src = System.IO.File.ReadAllText("./day05/src05.txt")

type Range =
    { DestStart: int64
      SrcStart: int64
      Length: int64 }

type Mapping =
    { From: string
      To: string
      Ranges: Range list }

let seedSrc =
    ((src.Split("\n\n")[0]).Split(": ")[1]).Split(" ")
    |> List.ofArray
    |> List.map System.Int64.Parse

let seeds =
    seedSrc
    |> List.splitInto (seedSrc.Length / 2)
    |> List.map (fun a -> (a[0], a[0] + a[1] - 1L))

let parseRange (r: string) : Range =
    let parts = r.Split(" ") |> List.ofArray |> List.map System.Int64.Parse

    { DestStart = parts[0]
      SrcStart = parts[1]
      Length = parts[2] }

let parseMapping (p: string array) : Mapping =
    let nameParts = p[0].Split("-to-")
    let numberParts = p[1].Split("\n")

    { From = nameParts[0]
      To = nameParts[1]
      Ranges = numberParts |> List.ofArray |> List.map parseRange }

let maps =
    src.Split("\n\n")
    |> List.ofArray
    |> List.skip 1
    |> List.map (fun r -> r.Split(" map:\n"))
    |> List.map parseMapping

let map (mapping: Mapping) (seed: int64) : int64 =
    let values =
        mapping.Ranges
        |> List.filter (fun r -> seed >= r.SrcStart && seed <= (r.SrcStart + r.Length - 1L))
        |> List.map (fun r -> r.DestStart + (seed - r.SrcStart))

    if values.IsEmpty then seed else values.Head

let possibleSeeds =
    (seeds |> List.map (fun (r1, r2) -> [ r1; r2 ]) |> List.reduce (@))
    @ (maps
       |> List.map (fun map ->
           map.Ranges
           |> List.map (fun range ->
               [ range.DestStart
                 (range.DestStart + range.Length - 1L)
                 range.SrcStart
                 (range.SrcStart + range.Length - 1L) ])
           |> List.reduce (@))
       |> List.reduce (@)
       |> List.filter (fun r -> seeds |> List.exists (fun (r1,r2) -> r >= r1 && r <= r2)))

let v =
    possibleSeeds
    |> List.map (fun r -> maps |> List.fold (fun s a -> map a s) r)
    |> List.min
