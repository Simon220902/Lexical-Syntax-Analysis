module DrawFiniteAutomata

open System.IO
open System.Diagnostics
open FiniteAutomata
module FA = FiniteAutomata

let generateDotFile filePath (startState : FA.StartState) (transitions : (FA.State*string*FA.State) list) (accepting : FA.State list) =
  let collectEdges transitions =
    let transitionMap = List.fold (fun acc (s1, sym, s2) ->
                                                            match Map.tryFind (s1, s2) acc with
                                                              | Some s ->
                                                                let s_ = s+","+sym
                                                                Map.add (s1, s2) s_ acc
                                                              | None ->
                                                                Map.add (s1, s2) sym acc
                                                        ) Map.empty transitions
    // Maybe reduce the transitions to a [...] form if they are over some length k
    let transitions = List.map (fun ((s1, s2), sym) -> (s1, sym, s2)) (Map.toList transitionMap)
    transitions
  let stateToString (state : FA.State) =
    let sid = match state with | Accepting sid  -> sid | NonAccepting sid -> sid
    match sid with
      | NumId n -> string n
      | CharId c -> string c
      | StrId s -> s
  let digraphHeader = "digraph G {\n    rankdir=LR;\n    node [shape = circle];\n    start [shape=point, style=invis];\n"
  let digraphStartArrow start = $"    start -> {stateToString (match start with Start s -> s)};\n"
  let digraphEdgeLine (n1 : FA.State) (sym : string) (n2 : FA.State) = $"    {(stateToString n1)} -> {(stateToString n2)} [label = \"{sym}\"];\n"
  let digraphAcceptNodeLine n = $"    {(stateToString n)} [shape = doublecircle];\n"
  let digraphFooter = "}"
  let uncurry3 f (a, b, c) = f a b c
  let dotContent =  [digraphHeader]
                  @ [digraphStartArrow startState]
                  @ (List.map (digraphEdgeLine |> uncurry3) (collectEdges transitions))
                  @ (List.map digraphAcceptNodeLine accepting)
                  @ [digraphFooter]
                  |> String.concat ""
  File.WriteAllText(filePath, dotContent)


let generateDotFileNFA (filePath : string) (nfa : FA.NFA) =
  let NFASymbolToString (sym : FA.NFASymbol) =
    match sym with
      | NFASymbol s -> string s
      | Epsilon -> "&epsilon;"
  let transitions = List.map (fun (s1, sym, s2) -> (s1, (NFASymbolToString sym), s2)) nfa.Transitions
  generateDotFile filePath nfa.Start transitions nfa.AcceptingStates

let generateDotFileDFA (filePath : string) (dfa : FA.DFA) =
  let DFASymbolToString (sym : FA.DFASymbol) = match sym with Symbol c -> string c
  let transitions = Map.foldBack (fun (s1, sym) s2 l -> (s1, (DFASymbolToString sym), s2)::l) dfa.Transitions []
  generateDotFile filePath dfa.Start transitions dfa.AcceptingStates

let runGraphviz (dotFilePath: string) (outputFilePath: string) =
    let processInfo = new ProcessStartInfo()
    processInfo.FileName <- "dot"
    processInfo.Arguments <- sprintf "-Tpng %s -o %s" dotFilePath outputFilePath
    processInfo.RedirectStandardOutput <- true
    processInfo.UseShellExecute <- false

    use p = new Process()
    p.StartInfo <- processInfo
    p.Start() |> ignore
    p.WaitForExit()
