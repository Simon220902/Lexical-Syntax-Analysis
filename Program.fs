open FSharp.Text.Lexing
open System.Text
open FiniteAutomata
open DrawFiniteAutomata
open RegexNFA
open Regex
open Lexer
open ContextFreeGrammar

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

// let parseString (s : string) : Regex.Exp =
//     // let untyped_prog = Parser.Prog Lexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s) // added to see output of parser
//     // do printfn "UNTYPED PROG PARSED: %A" untyped_prog
//     // untyped_prog
//     RegexParser.expr RegexLexer.Token <| LexBuffer<_>.FromBytes (Encoding.UTF8.GetBytes s)


// let regex1 =  "(a|b|c)+"
// let regex2 =  "abc"
// let regex3 = "((ab|c)?(de)*)"
// let regex4 = "[a-zA-Z\_]([a-zA-Z\_0-9]*)"
// let parsedRegex = (parseString regex4)
// printfn "REGEX = %s: %A" regex4 parsedRegex
// let regexNFA = regexToNFAWithPrefix "ABCDE" parsedRegex
// printfn "REGEX NFA:\n%s" (List.fold (fun acc t -> acc+(string t)+"\n") "" regexNFA.Transitions)
// let regexDFA = NFAtoDFA regexNFA

// let regexNFAdotFile = "visualisations/regexNFA.dot"
// let regexNFApngFile = "visualisations/regexNFA.png"
// DrawFiniteAutomata.generateDotFileNFA regexNFAdotFile regexNFA
// DrawFiniteAutomata.runGraphviz regexNFAdotFile regexNFApngFile

// let regexDFAdotFile = "visualisations/regexDFA.dot"
// let regexDFApngFile = "visualisations/regexDFA.png"
// DrawFiniteAutomata.generateDotFileDFA regexDFAdotFile regexDFA
// DrawFiniteAutomata.runGraphviz regexDFAdotFile regexDFApngFile

// // Now we can try running the regex via the DFA
// let exampleStr = "abdedededede" // for "((ab|c)?(de)*)" regex
// let exampleCharList = [for c in exampleStr -> c]
// let start = match regexDFA.Start with Start s -> s
// printfn "Can this RegexDFA parse %s: %A" exampleStr (FiniteAutomata.runDFA start regexDFA exampleCharList)

// let regexMinimized = FiniteAutomata.minimize regexDFA //IT IS NOT FULLY MINIMIZED YET ONLY DEADSTATE AND TOTAL MOVEFUNCTION IMPLEMENTED
// let regexMinimizeddotFile = "visualisations/regexMinimized.dot"
// let regexMinimizedpngFile = "visualisations/regexMinimized.png"
// DrawFiniteAutomata.generateDotFileDFA regexMinimizeddotFile regexMinimized
// DrawFiniteAutomata.runGraphviz regexMinimizeddotFile regexMinimizedpngFile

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

// let parseString (s : string) : Regex.Exp =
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

// First test of the lexer
// type Token =
//   | Number of int
//   | Plus
//   | Minus

// type LexemeFunction<'T> =
//   | FunctionNoArg of (unit -> 'T)
//   | FunctionStrArg of (string -> 'T)

// // The string will be the prefix on the states. AND THEY CANNOT OVERLAP!!
// type LexemeDefinition<'T> = (string * Exp * LexemeFunction<'T>)
// let numberRegex = parseString "[1-9]([0-9]*)"
// let plusRegex = parseString "\+"
// let minusRegex = parseString "\-"


// let makeNumberToken (s : string) : Token =
//   System.Int32.Parse(s) |> Number
// let makePlusToken () : Token = Plus
// let makeMinusToken () : Token = Minus

// let lexemeDefinitions = [("NUM", numberRegex, FunctionStrArg makeNumberToken); ("PLUS", plusRegex, FunctionNoArg makePlusToken); ("MINUS", minusRegex, FunctionNoArg makeMinusToken)]
// let (lexer, lexerNFA) = makeLexer lexemeDefinitions
// printfn "LEXER: %A" lexer

// let lexerNFAdotFile = "visualisations/lexerNFA.dot"
// let lexerNFApngFile = "visualisations/lexerNFA.png"
// DrawFiniteAutomata.generateDotFileNFA lexerNFAdotFile lexerNFA
// DrawFiniteAutomata.runGraphviz lexerNFAdotFile lexerNFApngFile


// let (lexerDFA, _) = lexer
// let lexerDFAdotFile = "visualisations/lexerDFA.dot"
// let lexerDFApngFile = "visualisations/lexerDFA.png"
// DrawFiniteAutomata.generateDotFileDFA lexerDFAdotFile lexerDFA
// DrawFiniteAutomata.runGraphviz lexerDFAdotFile lexerDFApngFile

// let sample = "123+456-789"
// let tokens = tokenize lexer sample
// printfn "TOKENS: %A" tokens



// TRYING TO WRITE THE REGEX LEXER FOR MY OWN LIBRARY
// let whitespace = [' ' '\t' '\r' '\n']+
// let backslash = [' '-'/' ':'-'@' '['-'`' '{'-'~' 't' 'r' 'n'] // Don't quite know about the last t, r and n?
// let bullshitPos = (0,0)
// let backslashRegex= Concat ((parseString "\\\\"), (parseString "[\ -\/\:-\@\[-\`\{-\~trn]"))
// printfn "BACKSLASH REGEX: %A" backslashRegex
// // let alphanum = ['0'-'9' 'A'-'Z' 'a'-'z']
// let alphanumRegex = parseString "[0-9A-Za-z]"
// let plusRegex = parseString "\+"
// let minusRegex = parseString    "\-"
// let starRegex = parseString "\*"
// let questionRegex = parseString "\?"
// let unionRegex = parseString "\|"
// let lparenRegex = parseString "\("
// let rparenRegex = parseString "\)"
// let lsparenRegex = parseString "\["
// let rsparenRegex = parseString "\]"


// let makeSpecialToken (s : string) = RegexParser.SPECIALCHAR (s, bullshitPos)
// let makeCharToken (s : string) = RegexParser.CHAR (s[0], bullshitPos)
// let makeStarToken () = RegexParser.STAR (bullshitPos)
// let makePlusToken () = RegexParser.PLUS (bullshitPos)
// let makeMinusToken () = RegexParser.MINUS (bullshitPos)
// let makeQuestionToken () = RegexParser.QUESTION (bullshitPos)
// let makeUnionToken () = RegexParser.UNION (bullshitPos)
// let makeLparenToken () = RegexParser.LPAREN (bullshitPos)
// let makeRparenToken () = RegexParser.RPAREN (bullshitPos)
// let makeLsparenToken () = RegexParser.LSPAREN (bullshitPos)
// let makeRsparenToken () = RegexParser.RSPAREN (bullshitPos)

// let lexemeDefinitions = [ ("SPECIALCHAR", backslashRegex, FunctionStrArg makeSpecialToken);
//                                                               ("CHAR", alphanumRegex, FunctionStrArg makeCharToken);
//                                                               ("STAR", starRegex, FunctionNoArg makeStarToken);
//                                                               ("PLUS", plusRegex, FunctionNoArg makePlusToken);
//                                                               ("MINUS", minusRegex, FunctionNoArg makeMinusToken);
//                                                               ("QUESTION", questionRegex, FunctionNoArg makeQuestionToken);
//                                                               ("UNION", unionRegex, FunctionNoArg makeUnionToken);
//                                                               ("LPAREN", lparenRegex, FunctionNoArg makeLparenToken);
//                                                               ("RPAREN", rparenRegex, FunctionNoArg makeRparenToken);
//                                                               ("LSPAREN", lsparenRegex, FunctionNoArg makeLsparenToken);
//                                                               ("RSPAREN", rsparenRegex, FunctionNoArg makeRsparenToken)]
// let (lexer, lexerNFA) = makeLexer lexemeDefinitions
// // printfn "LEXER: %A" lexer


// let lexerNFAdotFile = "visualisations/lexerNFA.dot"
// let lexerNFApngFile = "visualisations/lexerNFA.png"
// DrawFiniteAutomata.generateDotFileNFA lexerNFAdotFile lexerNFA
// DrawFiniteAutomata.runGraphviz lexerNFAdotFile lexerNFApngFile


// let (lexerDFA, _) = lexer
// let lexerDFAdotFile = "visualisations/lexerDFA.dot"
// let lexerDFApngFile = "visualisations/lexerDFA.png"
// DrawFiniteAutomata.generateDotFileDFA lexerDFAdotFile lexerDFA
// DrawFiniteAutomata.runGraphviz lexerDFAdotFile lexerDFApngFile

// let sample = "[0-9A-Za-z\*]*"//"a+b*c?d|e"
// let tokens = tokenize lexer sample
// printfn "TOKENS: %A" tokens


// // Function to parse a list of tokens
// let parseTokensFromList (tokens: RegexParser.token list) : Regex.Exp =
//   let createLexBuffer () =
//     LexBuffer<_>.FromChars [||] // Empty char array as dummy input

//   // Define a lexer function that returns tokens from the list
//   let lexerStub (tokens: RegexParser.token list) =
//     let mutable index = 0
//     fun (lexbuf: LexBuffer<_>) ->
//       if index < tokens.Length then
//         let token = tokens.[index]
//         index <- index + 1
//         token
//       else
//         RegexParser.EOF (0,0)  

//   let lexbuf = createLexBuffer ()
//   let lex = lexerStub tokens
//   RegexParser.expr lex lexbuf

// // Example usage
// let parsedExp = parseTokensFromList tokens
// printfn "Parsed Expression: %A" parsedExp

// Testing out CFG and left factorization (from IPS exam 2023 2.1 (d))
// type NT = S | A | B
// let alphabet = Set.ofList ['a';'b';'c';'d']
// let nonterminals = Set.ofList [S;A;B]
// let productions : Map<NT, (Symbol<char, NT> list) list> = Map.ofList [
//    (S, [[Terminal 'a'; NonTerminal A]])
//   ;(A, [[Terminal 'a'; NonTerminal B; Terminal 'b']])
//   ;(B, [[Terminal 'b'; NonTerminal A; Terminal 'c']
//        ;[Terminal 'b'; NonTerminal A; Terminal 'd']
//        ;[Terminal 'b']
//        ;[Terminal 'c']])]
// let cfg : CFG<char, NT> = {Alphabet = alphabet;
//                            NonTerminals = nonterminals;
//                            StartSymbol = S;
//                            Productions = productions
//                           }
// printfn "CFG: %A" cfg

// prettyPrintProductions cfg.Productions

// printfn "RUNNING LEFT FACTORIZATION:"
// let cfgLeftFactorized = leftFactorization cfg
// printfn "LEFT FACTORIZED CFG: %A" cfgLeftFactorized
// prettyPrintProductions cfgLeftFactorized.Productions
// It seems to miss the Prime (B, 1) -> Epsilon (though I think that is one of the steps that I simply ignore?)

// TESTING OUT NAIVE NULLABLE FUNCTION
// Testing out CFG and left factorization (from IPS exam 2023 2.1 (d))
// let rec naiveNullable (cfg : CFG<'T, 'N>) (p : Symbol<'T, 'N> list) : bool =
//   match p with
//     | [ Epsilon ] -> true
//     | [ Terminal _ ] -> false
//     | [ NonTerminal N ] ->
//       List.fold ( fun b p ->
//                    if b then b
//                    else (naiveNullable cfg p)
//                ) false cfg.Productions[N] // THIS WILL FAIL IF N HAS NO PRODUCTIONS BUT THAT IS PROBABLY ALRIGHT
//     | s :: ss ->
//       // let b_ = naiveNullable cfg [s]
//       // let b__ = (naiveNullable cfg ss)
//       // b_ && b__ // If we have the above code instead of the collected tail recursive statement below we get a stack overflow.
//       (naiveNullable cfg [s]) && (naiveNullable cfg ss)
//     | _ -> failwith (sprintf "UNEXPECTED CASE IN NULLABLE! VALUE WAS %A" p)

// type NT = S | X | B | A
// let alphabet = Set.ofList ['$';'a';'b';'c']
// let nonterminals = Set.ofList [S;X;A;B]
// let productions : Map<NT, (Symbol<char, NT> list) list> = Map.ofList [
//    (S, [[NonTerminal X; Terminal '$']])
//   ;(X, [[Terminal 'a'; NonTerminal B]])
//   ;(B, [[Terminal 'b'; NonTerminal A]
//        ;[Epsilon]])
//   ;(A, [[NonTerminal X; Terminal 'c']])]
// let cfg : CFG<char, NT> = {Alphabet = alphabet;
//                            NonTerminals = nonterminals;
//                            StartSymbol = S;
//                            Productions = productions
//                           }
// let nulls = List.map (fun p -> (p, naiveNullable cfg p)) (List.map (fun n -> [NonTerminal n]) (Set.toList cfg.NonTerminals))
// printfn "NULLS:"
// List.iter (fun (p, b) -> match p with [NonTerminal n] -> printfn "null(%A) = %b" n b | _ -> printfn "WHAT?") nulls
// THE NAIVE NULLLABLE FUNCTION SEEMS TO WORK

// Now trying the NullableMap function on the same CFG

// let nullMap = nullableMap cfg
// printfn "Nullable map:\n%A" nullMap
// let firstMap = firstMap cfg nullMap
// printfn "First map:\n%A" firstMap
// let followMap = followMap cfg nullMap firstMap
// printfn "Follow map:\n%A" followMap
// let lookaheadMap = lookaheadMap cfg nullMap firstMap followMap
// printfn "Lookahead map:\n%A" lookaheadMap
// printfn "IS LOOKAHEAD MAP DISJOINT: %A" (disjointLookaheadMap lookaheadMap)

// Trying epsilon free grammar
// S -> aSbS | bSaS | epsilon

// type NT = S
// let alphabet = Set.ofList ['a';'b']
// let nonterminals = Set.ofList [S]
// let productions : Map<NT, (Symbol<char, NT> list) list> = Map.ofList [
//    (S, [[Terminal 'a'; NonTerminal S; Terminal 'b'; NonTerminal S]
//        ;[Terminal 'b'; NonTerminal S; Terminal 'a'; NonTerminal S]
//        ;[Epsilon]])]
// let cfg : CFG<char, NT> = {Alphabet = alphabet;
//                            NonTerminals = nonterminals;
//                            StartSymbol = S;
//                            Productions = productions
//                           }

// let epsilonFree = epsilonFree cfg
// printfn "EPSILON FREE:%A" epsilonFree

// E -> E+T | T
// T -> T*F | F
// F -> (E) | v 
type NT = E | T | F
let alphabet = Set.ofList ['+';'*';'(';')';'v']
let nonterminals = Set.ofList [E;T;F]
let productions : Map<NT, (Symbol<char, NT> list) list> = Map.ofList [
   (E, [[NonTerminal E; Terminal '+'; NonTerminal T]
       ;[NonTerminal T]]);
   (T, [[NonTerminal T; Terminal '*'; NonTerminal F]
       ;[NonTerminal F]
       ;[NonTerminal E]]);
   (F, [[Terminal '('; NonTerminal E; Terminal ')']
       ;[Terminal 'v']
       ;[NonTerminal E]])
       ]
let cfg : CFG<char, NT> = {Alphabet = alphabet;
                           NonTerminals = nonterminals;
                           StartSymbol = E;
                           Productions = productions
                          }

let cfg_ = removeCycles cfg