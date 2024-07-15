open FiniteAutomata
open DrawFiniteAutomata

// let result = FiniteAutomata.readString FiniteAutomata.example FiniteAutomata.S0 (Seq.toList "aab")
// printfn "%A" result
// let dfa = FiniteAutomata.makeExampleDFA ()

// printfn "Is DFA proper: %A" (FiniteAutomata.checkDFA dfa)

// let dfas = "aaaaaabbbbbbb"
// let dfaslist = [for c in dfas -> c]
// let start = match dfa.Start with Start s -> s
// printfn "Can this DFA parse %s: %A" dfas (FiniteAutomata.runDFA start dfa dfaslist)


let nfa = FiniteAutomata.makeExampleNFA ()
// printfn "Is NFA proper: %A" (FiniteAutomata.checkNFA nfa)
// let emptySet : Set<FiniteAutomata.State> = Set.empty
// let s1ec = FiniteAutomata.epsilonClosure nfa.States[1] nfa emptySet

// printfn "EC of S2: %A" s1ec

let dfa1 = FiniteAutomata.NFAtoDFA nfa
printfn "DFA startState: %A" dfa1
printfn "CHECK DFA: %A" (FiniteAutomata.checkDFA dfa1)

let exampleNFAdotFile = "visualisations/exampleNFA.dot"
let exampleNFApngFile = "visualisations/exampleNFA.png"
DrawFiniteAutomata.generateDotFileNFA exampleNFAdotFile nfa
DrawFiniteAutomata.runGraphviz exampleNFAdotFile exampleNFApngFile

let exampleDFAdotFile = "visualisations/exampleDFA.dot"
let exampleDFApngFile = "visualisations/exampleDFA.png"
DrawFiniteAutomata.generateDotFileDFA exampleDFAdotFile dfa1
DrawFiniteAutomata.runGraphviz exampleDFAdotFile exampleDFApngFile