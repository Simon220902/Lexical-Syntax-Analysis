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
    RegexParser.expr RegexLexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s)


let regex1 =  "(a|b|c)+"
let regex2 =  "abc"
let regex3 = "((ab|c)?(de)*)"
let regex4 = "[a-zA-Z\_]([a-zA-Z\_0-9]*)"
let parsedRegex = (parseString regex4)
printfn "REGEX = %s: %A" regex4 parsedRegex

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

// let dfaToBeMin =
//   let a = makeDFASymbol 'a'
//   let b = makeDFASymbol 'b'
//   let c = makeDFASymbol 'c'
//   let s1 = NonAccepting (StrId "S1")
//   let s2 = Accepting (StrId "S2")
//   let s3 = Accepting (StrId "S3")
//   let s4 = NonAccepting (StrId "S4")
//   let s5 = Accepting (StrId "S5")
//   let s6 = NonAccepting (StrId "S6")
//   //Map<(State * DFASymbol), State>
//   let transitions = Map.ofList [((s1, a), s5)
//                                ;((s1, b), s2)
//                                ;((s1, c), s6)
//                                ;((s2, a), s5)
//                                ;((s2, b), s4)
//                                ;((s2, c), s3)
//                                ;((s3, a), s5)
//                                ;((s3, b), s4)
//                                ;((s3, c), s3)
//                                ;((s4, b), s6)
//                                ;((s4, c), s4)
//                                ;((s5, b), s6)
//                                ;((s5, c), s1)
//                                ;((s6, b), s4)
//                                ]
//   {
//     Alphabet = [a;b;c];
//     States = [s1;s2;s3;s4;s5;s6];
//     Start = Start s1; // the state needs to be in states
//     AcceptingStates = [s2;s3;s5]; // Needs to be a subset of States, only include accepting and include all accepting from states
//     Transitions = transitions
//   }

// printfn "IS DFA CORRECT: %A" (checkDFA dfaToBeMin)

// let dfaToBeMinDOT = "visualisations/dfaToBeMin.dot"
// let dfaToBeMinPNG = "visualisations/dfaToBeMin.png"
// DrawFiniteAutomata.generateDotFileDFA dfaToBeMinDOT dfaToBeMin
// DrawFiniteAutomata.runGraphviz dfaToBeMinDOT dfaToBeMinPNG

// let (dfaToBeMinWithDeadState, deadstate) = introduceDeadState dfaToBeMin
// printfn "IS DFA WITH DEADSTATE CORRECT: %A" (checkDFA dfaToBeMinWithDeadState)

// let dfaToBeMinWithDeadStateDOT = "visualisations/dfaToBeMinWithDeadState.dot"
// let dfaToBeMinWithDeadStatePNG = "visualisations/dfaToBeMinWithDeadState.png"
// DrawFiniteAutomata.generateDotFileDFA dfaToBeMinWithDeadStateDOT dfaToBeMinWithDeadState
// DrawFiniteAutomata.runGraphviz dfaToBeMinWithDeadStateDOT dfaToBeMinWithDeadStatePNG

// let dfaMinimized = minimize dfaToBeMin
// printfn "IS MINIMIZED DFA CORRECT: %A" (checkDFA dfaMinimized)

// let dfaMinimizedDOT = "visualisations/dfaMinimized.dot"
// let dfaMinimizedPNG = "visualisations/dfaMinimized.png"
// DrawFiniteAutomata.generateDotFileDFA dfaMinimizedDOT dfaMinimized
// DrawFiniteAutomata.runGraphviz dfaMinimizedDOT dfaMinimizedPNG

// let parseString (s : string) : AbSyn.Exp =
//     // let untyped_prog = Parser.Prog Lexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s) // added to see output of parser
//     // do printfn "UNTYPED PROG PARSED: %A" untyped_prog
//     // untyped_prog
//     RegexParser.expr RegexLexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s)

// let regex = "[\.-ab-z1]"
// let parsedRegex = (parseString regex)
// printfn "REGEX: %s PARSED: %A" regex parsedRegex
// let regexNFA = regexToNFA parsedRegex
// let regexDFA = NFAtoDFA regexNFA

// let regexNFAdotFile = "visualisations/regexNFA.dot"
// let regexNFApngFile = "visualisations/regexNFA.png"
// DrawFiniteAutomata.generateDotFileNFA regexNFAdotFile regexNFA
// DrawFiniteAutomata.runGraphviz regexNFAdotFile regexNFApngFile

// let regexDFAdotFile = "visualisations/regexDFA.dot"
// let regexDFApngFile = "visualisations/regexDFA.png"
// DrawFiniteAutomata.generateDotFileDFA regexDFAdotFile regexDFA
// DrawFiniteAutomata.runGraphviz regexDFAdotFile regexDFApngFile