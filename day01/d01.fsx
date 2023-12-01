let src = System.IO.File.ReadAllLines "./day01/src01.txt"

let validWords =
    [ ("eightwo", 82)
      ("eighthree", 83)
      ("nineight", 98)
      ("threeight", 38)
      ("fiveight", 58)
      ("oneight", 18)
      ("twone", 21)
      ("sevenine", 79)
      ("two", 2)
      ("one", 1)
      ("four", 4)
      ("five", 5)
      ("six", 6)
      ("seven", 7)
      ("nine", 9)
      ("three", 3)
      ("eight", 8) ]

let rec replacer (text: string) (values: (string * int) list) : string =
    if values.IsEmpty then
        text
    else
        let current = values.Head
        let currentText = fst current
        let currentNumber = snd current
        let changedText = text.Replace(currentText, $"{currentNumber}")
        replacer changedText (values.Tail)

let replacedSrc = src |> List.ofArray |> List.map (fun l -> replacer l validWords)

let result =
    replacedSrc
    |> List.map (fun x ->
        x.ToCharArray()
        |> List.ofArray
        |> List.filter (fun c -> System.Char.IsDigit c)
        |> List.map (fun c -> System.Int32.Parse(c.ToString())))
    |> List.map (fun r -> (r |> List.head, r |> List.last))
    |> List.map (fun (x, y) -> x * 10 + y)
    |> List.reduce (fun a b -> a + b)

printfn $"{result}"
