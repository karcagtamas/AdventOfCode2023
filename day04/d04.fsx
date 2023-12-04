let src = System.IO.File.ReadAllText("./day04/src04.txt")

type Card =
    { Number: int
      WinningNumbers: int list
      YourNumbers: int list }

type Result = { Number: int; Winned: int list }

let parseCard (row: string) : Card =
    let mainParts = row.Split(": ")
    let numberParts = mainParts[1].Split(" | ")

    { Number =
        System.Int32.Parse(
            mainParts[0].TrimEnd().Split(" ")
            |> List.ofArray
            |> List.where (fun t -> not (t = ""))
            |> List.last
        )
      WinningNumbers =
        numberParts[0].Split(" ")
        |> List.ofArray
        |> List.filter (fun t -> not (t = ""))
        |> List.map System.Int32.Parse
      YourNumbers =
        numberParts[1].Split(" ")
        |> List.ofArray
        |> List.filter (fun t -> not (t = ""))
        |> List.map System.Int32.Parse }

let parse (src: string) : Card list =
    src.Split("\n") |> List.ofArray |> List.map parseCard

let cards = parse src

let points =
    cards
    |> List.map (fun card ->
        card.YourNumbers
        |> List.filter (fun n -> card.WinningNumbers |> List.contains n)
        |> List.fold (fun acc a -> if acc = 0 then 1 else acc * 2) 0)
    |> List.sum

let copies =
    cards
    |> List.map (fun card ->
        { Number = card.Number
          Winned =
            [ (card.Number + 1) .. (card.Number
                                    + (card.YourNumbers
                                       |> List.filter (fun n -> card.WinningNumbers |> List.contains n)
                                       |> List.length)) ] })

let rec getCopies (number: int) (cValues: Result list) : int list =
    let original =
        cValues
        |> List.filter (fun c -> c.Number = number)
        |> List.map (fun c -> c.Winned)
        |> List.tryHead

    let res =
        match original with
        | None -> []
        | Some o ->
            if o.IsEmpty then
                []
            else
                [ o ]
                @ (o
                   |> List.map (fun i -> getCopies i cValues)
                   |> List.filter (fun c -> not (c.IsEmpty)))

    if (res.IsEmpty) then [] else res |> List.reduce (@)

let modifiedCopies =
    copies
    |> List.map (fun res -> res.Winned)
    |> List.filter (not << List.isEmpty)
    |> List.map (fun l -> l |> List.map (fun i -> [ i ] @ getCopies i copies) |> List.reduce (@))
    |> List.filter (not << List.isEmpty)
    |> List.reduce (@)
    |> List.length

let final = modifiedCopies + copies.Length
