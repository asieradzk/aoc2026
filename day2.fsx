let testInput1 = "obbvb"
let testInput2 = "roygbv"
let testInput3 = "vbgyor"
let testInput4 = "vvvvvv"
let testInput5 = "vrvbvg"
let testInput6 = "roygbvroygbvroygbv"

let actualInput = "oyoyryrrboorybovvyyrvvovryorvrbovoryovyvrryyyovrrovvryrorborobovoooyvybvrrbvvrrrobvvoooyorvbroyrryoboyvorvoyoyvrrvyroorvrrrovorvrrvrrrrrvbovbrvbyoryorrrorvbyoyvroororrroooobyrbrrobrvrrrrvooorobvrrovrovooryvyoobvvvrvvvyyroovrovrvbvrovbbyrrrorrbbvorbovyoovvbyoyyovrrrrbrvyrvyrvorrvryrorrrrvbrrvoryvrovyooyrvryrorbovrrvbryryoroboyooroooyyryorrvvryvooyovoboyovyryryyybyovrrvovooryyrryoboybvorrvrbbyvoyorovooyrobyrrryyooovvorvbobbryrrvvvorbrbvoorbrooroovboryvoryyyryobybbrrovoyvoryryrryrooooooyyrvvrvrrooovrvvryvyvrvoyorvyrbbbroyoyoooyroyyyoooryrryvryryvybrrrrbovvborvyyyvrvbvyyybyryryoyvvorvooooboorrooorrryvobbboyorrybrorvoyrrvryvoyrorboyryovoyoooorryrovrvvrrvrboobrvrvrvroobybyrryorvybvoyovrybyrroovrovrrovbyoroorvyvooooyrrooyovrrvborooroyyovbrroyvrbvyyvyoryyoovovoybrobryorovroyoorbvbyvyyrryorboyovoovybororrryvovvoryovoororvvryrrobrovyvovryvyovoryrryrvvvvybyrbyvvvybrrrrborororrrvvyvvorrybvvbyoyrrovrvvorvbrorrovrvrvoorovyvbyrbyboybbovorvborroovbryorvrrorrbvovororyrvyroovooyrbyvyrvvyrvryrvoyvoyyyrovvybyyrobrrrvrvyoorrbvrvyobbyvvyoyoyvryorrrororryvoryyoyvvvbvybrrybo"

type Waypoint =
    | Red
    | Orange
    | Yellow
    | Green
    | Blue
    | Violet


type Program =
    Waypoint list


let charToWaypoint char = 
    match char with
    | 'r' -> Red
    | 'o' -> Orange
    | 'y' -> Yellow
    | 'g' -> Green
    | 'b' -> Blue
    | 'v' -> Violet
//F# compiler is amazing you guys

let parseInput (input: string) : Program =
    input
    |> List.ofSeq
    |> List.map charToWaypoint
//F# compiler is insane you guys



let myProgram = parseInput actualInput


let next (input: Waypoint) : Waypoint =
    match input with
    | Red -> Orange
    | Orange -> Yellow
    | Yellow -> Green
    | Green -> Blue
    | Blue -> Violet
    | Violet -> Red

let prev (input: Waypoint) : Waypoint =
    match input with
    | Red -> Violet
    | Orange -> Red
    | Yellow -> Orange 
    | Green -> Yellow
    | Blue -> Green
    | Violet -> Blue

let rec distanceForward start destination acc : int =
    match start with
    | w when w = destination -> acc
    | _ -> distanceForward (next start) destination acc+1

let rec distanceBackward start destination acc : int =
    match start with 
    | w when w = destination -> acc
    | _ -> distanceBackward (prev start) destination acc+1


let distanceToWaypoint (start: Waypoint) (destination: Waypoint) : int =
    let fwd = distanceForward start destination 0
    let bwd = distanceBackward start destination 0

    // min fwd bwd read the instruction wrong theres no bwd lol
    fwd


let rec ProgramDistance (program: Program) acc = 
    match program with
    | [] | [_]-> acc
    | start :: next :: rest when start = next -> ProgramDistance (next :: rest) (acc+6)
    | start :: next :: rest -> ProgramDistance (next :: rest) (acc+distanceToWaypoint start next)

let myDistance = ProgramDistance (Red :: myProgram)0

printfn "%d" myDistance


//pt2

let explode (program: Program) : Map<Waypoint, int> =
    program |> List.countBy id |> Map.ofList

let exploded = explode myProgram

let remaining (counts: Map<Waypoint, int>) =
    counts |> Map.toList |> List.filter (fun (_, n) -> n > 0)

let decrement (color: Waypoint) (counts: Map<Waypoint, int>) =
    counts |> Map.change color (Option.map (fun n -> n - 1))


let bestNext (current: Waypoint) (counts: Map<Waypoint, int>) : Waypoint option =
    counts
    |> remaining
    |> List.sortBy (fun (c, _) -> distanceBackward current c 0)
    |> List.tryHead
    |> Option.map fst


let rec assemble (current: Waypoint) (counts: Map<Waypoint, int>) : Program =
    match bestNext current counts with
    | None -> []
    | Some color -> color :: assemble color (decrement color counts)

let pt2 =
    explode myProgram
    |> assemble Red
    |> fun rearranged -> ProgramDistance (Red :: rearranged) 0

printfn "%d" pt2