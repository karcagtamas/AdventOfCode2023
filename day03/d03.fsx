let src = System.IO.File.ReadAllText "./day03/src03.txt"

type Cell = { X: int; Y: int; C: char }
type Number = { Value: int; ValidBy: Cell Set }

let spec = [ '*'; '@'; '#'; '/'; '='; '+'; '-'; '%'; '$'; '&' ]
let gear = '*'

let rows =
    src.Split("\n")
    |> List.ofArray
    |> List.map (fun row -> row.ToCharArray() |> List.ofArray)
    |> List.where (fun r -> not (r.IsEmpty))

let isValid (ctx: char list list) (x: int) (y: int) (rows: int) (cols: int) : Cell Set =
    let mutable res: Cell list = []

    for i = max (x - 1) 0 to min (x + 1) rows do
        for j = max (y - 1) 0 to min (y + 1) cols do
            let c = ctx[i][j]

            if spec |> List.contains c then
                res <- res @ [ { X = i; Y = j; C = c } ]

    Set.ofList res

let find (ctx: char list list) : Number list =
    let rows = ctx.Length - 1
    let cols = ctx[0].Length - 1

    let mutable result: Number list = []

    for i = 0 to rows do
        let mutable numbers: char list = []
        let mutable valid = false
        let mutable validBy: Cell Set = set []

        for j = 0 to cols do
            if System.Char.IsDigit(ctx[i][j]) then
                numbers <- numbers @ [ ctx[i][j] ]

                validBy <- isValid ctx i j rows cols |> Set.union validBy
                valid <- valid || not (validBy.IsEmpty)
            else if not (numbers.IsEmpty) then
                if valid then
                    result <-
                        result
                        @ [ { Value = System.Int32.Parse(numbers |> List.map string |> List.reduce (+))
                              ValidBy = validBy } ]

                numbers <- []
                valid <- false
                validBy <- set []

        if not (numbers.IsEmpty) && valid then
            result <-
                result
                @ [ { Value = System.Int32.Parse(numbers |> List.map string |> List.reduce (+))
                      ValidBy = validBy } ]

        numbers <- []
        valid <- false
        validBy <- set []

    result

let numbers = find rows

let sum = numbers |> List.sumBy (fun x -> x.Value)

let f =
    numbers
    |> List.where (fun n -> n.ValidBy |> Set.exists (fun v -> v.C = gear))
    |> List.groupBy (fun n -> n.ValidBy)
    |> List.where (fun (c, n) -> n.Length = 2)
    |> List.map (fun (x, n) -> n |> List.map (fun e -> e.Value) |> List.reduce (*))
    |> List.reduce (+)
