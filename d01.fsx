let src = System.IO.File.ReadAllLines "./src01.txt"

let validWords =
    [ ("one", 1)
      ("two", 2)
      ("three", 3)
      ("four", 4)
      ("five", 5)
      ("six", 6)
      ("sevent", 7)
      ("eight", 8)
      ("nine", 9) ]

let rec replacer (text: string, values: (string * int) list) : string =
    if values.IsEmpty then
        text
    else
        let current = values.Head
        let currentText = fst current
        let currentNumber = snd current
        let changedText = text.Replace(currentText, $"{currentNumber}")
        replacer (changedText, (values.Tail))

let result =
    src
    |> List.ofArray
    |> List.map (fun l -> replacer (l, validWords))
    |> List.map (fun x ->
        x.ToCharArray()
        |> List.ofArray
        |> List.filter (fun c -> System.Char.IsDigit c)
        |> List.map (fun c -> System.Int32.Parse(c.ToString())))
    |> List.map (fun r -> (r |> List.head, r |> List.last))
    |> List.map (fun (x, y) -> x * 10 + y)
    |> List.reduce (fun a b -> a + b)

printfn $"{result}"
