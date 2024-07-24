module Lexer
open FiniteAutomata
open RegexNFA
open Regex


(*
  From "Introduction to Compiler Design" p. 25
  Construction of combined DFA:
  (1) Construct NFAs N1, N2, ..., Nn for each of r1, r2, ..., rn.
  (2) Mark the accepting states of the NFAs by the name of the tokens they accept.
  (3) Combine the NFAs to a single NFA by adding a new starting state which has
      epsilon-transitions to each of the starting states of the NFAs.
  (4) Convert combined NFA to a DFA.
  (5) Each accepting state of the DFA consists of a set of NFA states, at least one
      of which is an accepting state whcih we marked by the token type in step 2.
      These marks are used to mark the aceptiing states of the DFA, so each of these
      will indicate all the token types it accepts.
  
  If the same accepting state in the DFA can accept several different token types
  it is because these overlap. This is not unusual, as keywords usually overlap with
  variable names and a description of floating point constants may include integer
  constants as well. In such cases we can do one of two things:

  - Let the lexer generator generate an error and require the user to make sure the tokens are disjoint.
  - Let the user of the lexer generator choose which of the tokens is preferred. (THIS IS PREFERRED)
*)

(*
  Ok so how do I wanna go about this?
  I need a way to couple a regex with some token type.
  The way to do this is simply to take either a function with no input or one that takes one string and outputs some Token. (The user should be able to define the latter)
  (This should also have some explicit prioritization (i.e. keywords over identifiers))

  For the NFA give the states a specific prefix.

*)

type LexemeFunction<'T> =
  | FunctionNoArg of (unit -> 'T)
  | FunctionStrArg of (string -> 'T)

// The string will be the prefix on the states. AND THEY CANNOT OVERLAP!!
type LexemeDefinition<'T> = (string * Exp * LexemeFunction<'T>)

//       combined DFA
type Lexer<'T> = (DFA * (State*LexemeFunction<'T>) list) //Since LexemeFunction<'T> is not comparable it needs to be a list since Map is not supported

let makeLexer (lexemeDefinitions : LexemeDefinition<'T> list) : (Lexer<'T>*NFA) =
  let lexemeDefsNFAs = List.map (fun (prefix, regex, f) -> (prefix, (regexToNFAWithPrefix prefix regex), f)) lexemeDefinitions
  List.iter (fun (prefix, nfa, f) -> printfn "PREFIX: %s NFA: %A" prefix nfa) lexemeDefsNFAs
  let lexemeFunctions = List.map (fun (prefix, regex, f) -> f) lexemeDefinitions
  // In the NFA->DFA function we need to know which states correspond. (the int is the index in lexemeFunctions)
  let ((NFAEndStateToLexemeFunction : Map<State, int>), _) = List.fold  (fun (m, i) (prefix, (nfa : NFA), f) ->
                                                                                  match List.tryFind (fun state -> match state with Accepting (StrId s) -> s.EndsWith "_END" | _ -> false) nfa.AcceptingStates with
                                                                                    | Some endState ->
                                                                                      ((Map.add endState i m), i+1)
                                                                                    | None ->
                                                                                      let errorMsg = $"Expected END state to be formatted as {prefix}_END"
                                                                                      failwith errorMsg
                                                                                ) (Map.empty, 0) lexemeDefsNFAs
  let combinedNFA : NFA =
    let combinedStartState = NonAccepting (StrId "START")
    let (combinedAlphabet, combinedStates, combinedAcceptingSates, combinedTransitions) = List.fold  (fun (ca, cs, cas, ct) (_, (nfa : NFA), _) ->
                                                                                                                          let addListToSet l s = Set.union s (Set.ofList l)
                                                                                                                          let newTransitions = (combinedStartState, Epsilon, (match nfa.Start with Start s -> s))::nfa.Transitions
                                                                                                                          ((addListToSet nfa.Alphabet ca), (addListToSet nfa.States cs), (addListToSet nfa.AcceptingStates cas), ct@newTransitions)
                                                                                                                        ) (Set.empty, Set.empty, Set.empty, []) lexemeDefsNFAs
    {
      Alphabet = Set.toList combinedAlphabet;
      States = Set.toList combinedStates;
      Start = Start combinedStartState;
      AcceptingStates = Set.toList combinedAcceptingSates;
      Transitions = combinedTransitions
    }
  printfn "COMBINED NFA: %A" combinedNFA
  
  let (combinedDFA, _NFAtoDFAmap) = NFAtoDFAWithStatesMap combinedNFA
  // TO DO
  // Find the LEXEME FUNCTIONS that are the correct ones for the respective new DFA states (i.e. the ones that have the highest priority)
  // Maybe change the Lexer type to just DFA*((State*LexemeFunction<'T>) list)
  let highestPriorityLexemeFunction (statesNFA : Set<State>) : LexemeFunction<'T> =
    statesNFA
    |> Set.filter (fun state ->
                    match Map.tryFind state NFAEndStateToLexemeFunction with
                      | Some i -> true
                      | None -> false
                  )
    |> Set.map (fun state -> Map.find state NFAEndStateToLexemeFunction)
    |> Set.minElement
    |> (fun i -> lexemeFunctions[i])
  
  let DFAStateLexemeFunctions : (State*LexemeFunction<'T>) list =
    List.filter (fun (statesNFA, stateDFA) ->
                  List.contains stateDFA combinedDFA.AcceptingStates
                ) (Map.toList _NFAtoDFAmap)
    |> List.map (fun (statesNFA, stateDFA) ->
                  (stateDFA, (highestPriorityLexemeFunction statesNFA))
                )
  ((combinedDFA, DFAStateLexemeFunctions), combinedNFA)

let tokenize (lexer : Lexer<'T>) (input : string) : 'T list =
  let charListToString (cs : char list) : string =
    List.fold (fun s c -> s + (string c)) "" cs
  
  let (lexerDFA, lexerFunctions) = lexer
  //                                                                                      ((End state, chomped chars), left over chars
  let rec chompLongest (dfa : DFA) (input : char list) (curState : State) (chomped : char list) : ((State * (char list))*char list) =
    match input with
      | [] ->
        match curState with
          | Accepting _ ->
            ((curState, chomped), [])
          | NonAccepting _ ->
            let errorMsg = $"LEXER ERROR: Reached end of input but in a NonAccepting state: {curState}"
            failwith errorMsg
      | c::cs ->
        match Map.tryFind (curState, Symbol c) dfa.Transitions with
          | Some st ->
            chompLongest dfa cs st (c::chomped)
          | None ->
            match curState with
              | Accepting _ ->
                ((curState, chomped), c::cs)
              | NonAccepting _ ->
                let errorMsg = $"LEXER ERROR: No transition on state {curState} for symbol {c}"
                failwith errorMsg
    
  let inputChars = List.ofSeq input

  let rec tokenizeHelper (tokens : 'T list) (input : char list) : 'T list =
    match input with
      | c::cs ->
        let ((endState, chomped), leftOver) = chompLongest lexerDFA input (match lexerDFA.Start with Start s -> s) []
        let lexerFunctionOpt = List.fold (fun fopt (s, f) -> if s = endState then Some f else fopt) None lexerFunctions
        match lexerFunctionOpt with
          | Some lexerFunc ->
            let newTokens =  match lexerFunc with
                                        | FunctionNoArg f -> (f ())::tokens
                                        | FunctionStrArg f -> (f (charListToString (List.rev chomped)))::tokens
            tokenizeHelper newTokens leftOver
          | None ->
            let errorMsg = $"LEXER ERROR: No lexer function for state {endState}"
            failwith errorMsg
      | [] -> tokens
  
  tokenizeHelper [] inputChars
  |> List.rev
          
// let rec runDFA (curState : State) (dfa : DFA) (s : char list) : (State option) = // The resulting (accepting) state, if any.
//   match s with
//     | [] ->
//       match curState with
//         | Accepting st ->
//           Some curState
//         | NonAccepting st ->
//           printfn "Reached end of input in NonAcceptingState"
//           None
//     | c :: cs ->
//       match Map.tryFind (curState, Symbol c) dfa.Transitions with
//         | Some st ->
//           runDFA st dfa cs
//         | None ->
//           printfn "No %c transition on state %A" c curState
//           None
