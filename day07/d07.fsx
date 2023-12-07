let srcOld =
    """32T3K 765
T55J5 684
KK677 28
KTJJT 220
QQQJA 483"""

let src = System.IO.File.ReadAllText("./day07/src07.txt")
let order = [ 'A'; 'K'; 'Q'; 'T'; '9'; '8'; '7'; '6'; '5'; '4'; '3'; '2'; 'J' ]

type Type =
    | FiveOfKind
    | FourOfKind
    | FullHouse
    | ThreeOfKind
    | TwoPair
    | OnePair
    | HighCard

let typeOrder =
    [ FiveOfKind; FourOfKind; FullHouse; ThreeOfKind; TwoPair; OnePair; HighCard ]

type Hand = { Cards: string; Bid: int; Type: Type }

let proposeCard (uniques: (char * int) list) : char =
    let poss =
        uniques
        |> List.filter (fun (x, _) -> x <> 'J')
        |> List.sortBy (fun (x, y) -> y)
        |> List.rev

    if poss.IsEmpty then order[0] else (fst (poss |> List.head))

let getHandType (cards: string) : Type =
    let mutable uniques =
        cards.ToCharArray()
        |> List.ofArray
        |> List.groupBy (fun x -> x)
        |> List.map (fun (c, l) -> (c, l |> List.length))

    let hasJoker = uniques |> List.exists (fun (c, _) -> c = 'J')

    let newCards = cards.Replace("J", (proposeCard uniques).ToString())

    uniques <-
        newCards.ToCharArray()
        |> List.ofArray
        |> List.groupBy (fun x -> x)
        |> List.map (fun (c, l) -> (c, l |> List.length))

    if uniques.Length = 1 then
        FiveOfKind
    elif uniques.Length = 2 then
        if uniques |> List.exists (fun (c, l) -> l = 4) then
            FourOfKind
        else
            FullHouse
    elif uniques.Length = 3 then
        if uniques |> List.exists (fun (_, l) -> l = 3) then
            ThreeOfKind
        else
            TwoPair
    elif uniques.Length = 4 then
        OnePair
    else
        HighCard

let parseHand (row: string) : Hand =
    let parts = row.Split(" ")

    let cards = parts[0]

    { Cards = cards
      Bid = System.Int32.Parse(parts[1])
      Type = getHandType cards }

let compareHands (a: Hand) (b: Hand) : int =
    if a.Type <> b.Type then
        let ihA = typeOrder |> List.findIndex (fun o -> o = a.Type)
        let ihB = typeOrder |> List.findIndex (fun o -> o = b.Type)

        if ihA > ihB then 1 else -1
    else
        let mutable result = 0

        for i = 0 to 4 do
            if (result = 0 && a.Cards[i] <> b.Cards[i]) then
                let iA = order |> List.findIndex (fun o -> o = a.Cards[i])
                let iB = order |> List.findIndex (fun o -> o = b.Cards[i])

                if iA > iB then result <- 1 else result <- -1

        result

let hands =
    src.Split("\n")
    |> List.ofArray
    |> List.map parseHand
    |> List.sortWith compareHands
    |> List.rev
    |> List.indexed
    |> List.map (fun (i, h) -> (i + 1) * h.Bid)
    |> List.sum
