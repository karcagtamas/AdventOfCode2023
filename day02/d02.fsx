type Draw = { Number: int; Color: string }

type DrawSet = { Draws: Draw list }

type Game = { Id: int; Sets: DrawSet list }

let maxNumbers = [ ("red", 12); ("green", 13); ("blue", 14) ]

let src = System.IO.File.ReadAllText "./day02/src02.txt"

let parseDraw (src: string) : Draw =
    let parts = src.Split(" ")

    { Number = System.Int32.Parse(parts[0])
      Color = parts[1] }

let parseDraws (src: string) : Draw list =
    src.Split(",")
    |> List.ofArray
    |> List.map (fun x -> x.Trim())
    |> List.map parseDraw

let parseSets (src: string) : DrawSet list =
    src.Split(";") |> List.ofArray |> List.map (fun s -> { Draws = parseDraws s })

let parseGame (src: string) : Game =
    let parts = src.Split(":")
    let gameParts = parts[0].Split(" ")

    { Id = System.Int32.Parse(gameParts[1])
      Sets = parseSets parts[1] }

let parse (src: string) : Game list =
    src.Split("\n") |> List.ofArray |> List.map parseGame

let games = parse src

let isValid (color: string) (number: int) : bool =
    maxNumbers
    |> List.filter (fun (c, n) -> c = color && number <= n)
    |> List.isEmpty
    |> not

let validGames =
    games
    |> List.filter (fun game ->
        game.Sets
        |> List.forall (fun s -> s.Draws |> List.forall (fun d -> isValid d.Color d.Number)))

let sumOfValidGames = validGames |> List.sumBy (fun g -> g.Id)

let minimumSet (sets: DrawSet list) : DrawSet =
    let all = sets |> List.fold (fun a b -> a @ b.Draws) []
    let colors = all |> List.map (fun d -> d.Color) |> List.distinct

    { Draws =
        colors
        |> List.map (fun c ->
            { Color = c
              Number =
                all
                |> List.where (fun a -> a.Color = c)
                |> List.map (fun a -> a.Number)
                |> List.max }) }

let power =
    games
    |> List.map (fun game -> game.Sets |> minimumSet)
    |> List.map (fun s -> s.Draws |> List.map (fun d -> d.Number) |> List.reduce (fun a b -> a * b))
    |> List.sum
