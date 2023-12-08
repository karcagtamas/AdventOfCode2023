let src1 =
    """RL

AAA = (BBB, CCC)
BBB = (DDD, EEE)
CCC = (ZZZ, GGG)
DDD = (DDD, DDD)
EEE = (EEE, EEE)
GGG = (GGG, GGG)
ZZZ = (ZZZ, ZZZ)"""

let src2 =
    """LLR

AAA = (BBB, BBB)
BBB = (AAA, ZZZ)
ZZZ = (ZZZ, ZZZ)"""

let src3 =
    """LR

11A = (11B, XXX)
11B = (XXX, 11Z)
11Z = (11B, XXX)
22A = (22B, XXX)
22B = (22C, 22C)
22C = (22Z, 22Z)
22Z = (22B, 22B)
XXX = (XXX, XXX)"""

let src = System.IO.File.ReadAllText("./day08/src08.txt")

let instructions = (src.Split("\n\n")[0]).ToCharArray() |> List.ofArray

type Node =
    { Name: string
      Dirs: (string * string) }

let parseNode (row: string) : Node =
    let parts = row.Split(" = ")
    let dirs = parts[1].Replace("(", "").Replace(")", "").Split(", ")

    { Name = parts[0]
      Dirs = (dirs[0], dirs[1]) }

let nodes = (src.Split("\n\n")[1]).Split("\n") |> List.ofArray |> List.map parseNode

let startName = "AAA"
let endName = "ZZZ"

let rec takeStep (name: string) (current: int) (instructionIndex: int) : int =
    if name = endName then
        current
    else
        let node = nodes |> List.find (fun n -> n.Name = name)
        let instruction = instructions[instructionIndex]

        let mutable nextName = "AAA"

        if instruction = 'L' then
            nextName <- fst node.Dirs
        else
            nextName <- snd node.Dirs

        let nextInstructionIndex =
            if instructionIndex = instructions.Length - 1 then
                0
            else
                instructionIndex + 1

        takeStep nextName (current + 1) nextInstructionIndex

// let result = takeStep startName 0 0

let rec takeSteps (entries: Node list) (current: int64) (instructionIndex: int) : int64 =
    if entries |> List.forall (fun n -> n.Name.EndsWith("Z")) then
        current
    else
        let instruction = instructions[instructionIndex]

        let newNodes =
            entries
            |> List.map (fun n -> if instruction = 'L' then fst n.Dirs else snd n.Dirs)
            |> List.map (fun name -> nodes |> List.find (fun n -> n.Name = name))

        let nextInstructionIndex =
            if instructionIndex = instructions.Length - 1 then
                0
            else
                instructionIndex + 1

        takeSteps newNodes (current + 1L) nextInstructionIndex

let possibleStart = nodes |> List.filter (fun n -> n.Name.EndsWith("A"))

let result = takeSteps possibleStart 0 0
