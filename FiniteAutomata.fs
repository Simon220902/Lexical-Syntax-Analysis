module FiniteAutomata

type LexingStatus = Success | Fail of string

type DFASymbol = Symbol of char
type NFASymbol =
  | Symbol of char
  | Epsilon

type StateIdentifier =
  | NumId of int
  | CharId of char
  | StrId of string

type State =
  | Accepting of StateIdentifier
  | NonAccepting of StateIdentifier

type StartState =
  | Start of State

type NFATransitions = Map<(State * NFASymbol), State>

type NFA = {
  Alphabet: NFASymbol list
  States: State list
  Start: StartState // the state needs to be in states
  AcceptingStates: State list // Needs to be a subset of States, only include accepting and include all accepting from states
  Transitions: NFATransitions // should maybe become a table?
}

let a = Symbol 'a'
let b = Symbol 'b'
let eps = Epsilon
let S0 = NonAccepting (StrId "S0")
let S1 = NonAccepting (StrId "S1")
let S2 = Accepting (StrId "S2")

let example = {
  Alphabet = [a ; b ; eps]
  States = [S0 ; S1 ; S2]
  Start = Start S0 // the state needs to be in states
  AcceptingStates = [S2] // Needs to be a subset of States, only include accepting and include all accepting from states
  Transitions = Map.ofList [((S0, a), S1) ; ((S1, eps), S0) ; ((S1, b), S2)] // should maybe become a table?
}

// THIS IS NOT CORRECT SINCE IT DOES NOT CHECK MULTIPLE DIFFERENT WAYS OF THE EPSILON CLOSURE...
let rec readString (nfa : NFA) (curstate : State) (s : list<char>) : LexingStatus = 
  match s with
    | c :: [] ->
      printfn "LAST CHAR: %A" c
      match nfa.Transitions.TryFind (curstate, Symbol c) with
        | Some new_state ->
          if List.contains new_state nfa.AcceptingStates then
            Success
          else
            Fail "Last state was not accepting"
        | None ->
          Fail "Curstate did not have transition on char"
    | c :: cs ->
      printfn "CHOMPING CHAR: %A" c
      match nfa.Transitions.TryFind (curstate, Symbol c) with
        | Some new_state ->
          readString nfa new_state cs
        | None ->
          Fail "Curstate did not have transition on char"