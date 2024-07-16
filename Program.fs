open FSharp.Text.Lexing
open System.Text
open FiniteAutomata
open DrawFiniteAutomata
open RegexNFA

// // let result = FiniteAutomata.readString FiniteAutomata.example FiniteAutomata.S0 (Seq.toList "aab")
// // printfn "%A" result
// // let dfa = FiniteAutomata.makeExampleDFA ()

// // printfn "Is DFA proper: %A" (FiniteAutomata.checkDFA dfa)

// // let dfas = "aaaaaabbbbbbb"
// // let dfaslist = [for c in dfas -> c]
// // let start = match dfa.Start with Start s -> s
// // printfn "Can this DFA parse %s: %A" dfas (FiniteAutomata.runDFA start dfa dfaslist)


// let nfa = FiniteAutomata.makeExampleNFA ()
// // printfn "Is NFA proper: %A" (FiniteAutomata.checkNFA nfa)
// // let emptySet : Set<FiniteAutomata.State> = Set.empty
// // let s1ec = FiniteAutomata.epsilonClosure nfa.States[1] nfa emptySet

// // printfn "EC of S2: %A" s1ec

// let dfa1 = FiniteAutomata.NFAtoDFA nfa
// printfn "DFA startState: %A" dfa1
// printfn "CHECK DFA: %A" (FiniteAutomata.checkDFA dfa1)

// let exampleNFAdotFile = "visualisations/exampleNFA.dot"
// let exampleNFApngFile = "visualisations/exampleNFA.png"
// DrawFiniteAutomata.generateDotFileNFA exampleNFAdotFile nfa
// DrawFiniteAutomata.runGraphviz exampleNFAdotFile exampleNFApngFile

// let exampleDFAdotFile = "visualisations/exampleDFA.dot"
// let exampleDFApngFile = "visualisations/exampleDFA.png"
// DrawFiniteAutomata.generateDotFileDFA exampleDFAdotFile dfa1
// DrawFiniteAutomata.runGraphviz exampleDFAdotFile exampleDFApngFile

let parseString (s : string) : AbSyn.Exp =
    // let untyped_prog = Parser.Prog Lexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s) // added to see output of parser
    // do printfn "UNTYPED PROG PARSED: %A" untyped_prog
    // untyped_prog
    Parser.expr Lexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s)


let regex1 =  "(a|b|c)+"
let regex2 =  "abc"
let regex3 = "((ab|c)?(de)*)"
let parsedRegex = (parseString regex3)
printfn "REGEX = %s: %A" regex3 parsedRegex

let regexNFA = regexToNFA parsedRegex
let regexDFA = NFAtoDFA regexNFA

let regexNFAdotFile = "visualisations/regexNFA.dot"
let regexNFApngFile = "visualisations/regexNFA.png"
DrawFiniteAutomata.generateDotFileNFA regexNFAdotFile regexNFA
DrawFiniteAutomata.runGraphviz regexNFAdotFile regexNFApngFile

let regexDFAdotFile = "visualisations/regexDFA.dot"
let regexDFApngFile = "visualisations/regexDFA.png"
DrawFiniteAutomata.generateDotFileDFA regexDFAdotFile regexDFA
DrawFiniteAutomata.runGraphviz regexDFAdotFile regexDFApngFile

// Now we can try running the regex via the DFA
let exampleStr = "abdedededede" // for "((ab|c)?(de)*)" regex
let exampleCharList = [for c in exampleStr -> c]
let start = match regexDFA.Start with Start s -> s
printfn "Can this RegexDFA parse %s: %A" exampleStr (FiniteAutomata.runDFA start regexDFA exampleCharList)

let regexMinimized = FiniteAutomata.minimize regexDFA //IT IS NOT FULLY MINIMIZED YET ONLY DEADSTATE AND TOTAL MOVEFUNCTION IMPLEMENTED
let regexMinimizeddotFile = "visualisations/regexMinimized.dot"
let regexMinimizedpngFile = "visualisations/regexMinimized.png"
DrawFiniteAutomata.generateDotFileDFA regexMinimizeddotFile regexMinimized
DrawFiniteAutomata.runGraphviz regexMinimizeddotFile regexMinimizedpngFile