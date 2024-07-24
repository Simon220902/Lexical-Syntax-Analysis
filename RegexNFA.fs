module RegexNFA

open Regex
open FiniteAutomata

//THE BELOW IS A BIT CURSED
let mutable prefix = "S"
let mutable stateIDnum = 0
let newNonAcceptingState () =
  stateIDnum <- stateIDnum + 1
  NonAccepting (StrId (prefix+(string stateIDnum)))

// NFA Translation Intermediate
type NFATransInter = (State list) * NFATransitions * StartState


let charTransition (startState : State) (nextState : State) (c : char) : (State * NFASymbol * State) = (startState, NFASymbol c, nextState) 

let intervalTransitions (startState : State) (nextState : State) (c1 : char) (c2 : char) : (State * NFASymbol * State) list =
  let chars = [for c in c1 .. c2 -> c]
  if chars.Length = 0 then
    failwith $"Interval malformed {c1}-{c2}"
  else
    List.map (charTransition startState nextState) chars

let rec translateNFA (e : Exp)  (nextState : State) : NFATransInter =
  match e with
    | Star (e_, _) ->
      starNFA e_ nextState
    | Plus (e_, _) ->
      plusNFA e_ nextState
    | Question (e_, _) ->
      questionNFA e_ nextState
    | Concat (e1, e2) ->
      concatNFA e1 e2 nextState
    | Union (e1, e2, _) ->
      unionNFA e1 e2 nextState
    | Char (c, _) ->
      charNFA c nextState
    | Intervals (intervals, _) ->
      intervalsNFA intervals nextState
      
      

and charNFA (c : char) (nextState : State) : NFATransInter =
  let state = newNonAcceptingState ()
  ([state], [charTransition state nextState c], Start state)

and concatNFA (s : Exp) (t : Exp) (nextState : State) : NFATransInter =
  let (tStateList, tTransitions, Start tStartState) = translateNFA t nextState
  let (sStateList, sTransitions, sStart) = translateNFA s tStartState
  (sStateList@tStateList, sTransitions@tTransitions, sStart)

and unionNFA (s : Exp) (t : Exp) (nextState : State) : NFATransInter =
  let unionStartState = newNonAcceptingState ()
  let unionEndState = newNonAcceptingState ()

  let (sStateList, sTransitions, Start sStartState) = translateNFA s unionEndState
  let (tStateList, tTransitions, Start tStartState) = translateNFA t unionEndState

  let states = [unionStartState]@sStateList@tStateList@[unionEndState]
  let transitions = [ (unionStartState, Epsilon, sStartState)
                    ; (unionStartState, Epsilon, tStartState)]
                    @ sTransitions
                    @ tTransitions
                    @ [(unionEndState, Epsilon, nextState)]
  (states, transitions, Start unionStartState)

and starNFA (s : Exp) (nextState : State) : NFATransInter =
  let starState = newNonAcceptingState ()
  let (sStateList, sTransitions, Start sStartState) = translateNFA s starState
  (starState::sStateList, [(starState, Epsilon, sStartState)]@sTransitions@[(starState, Epsilon, nextState)], Start starState)

// Using the optimized expression from p. 11 in Introduction to Compiler Design by Torben Mogensen
and plusNFA (s : Exp) (nextState : State) : NFATransInter =
  let plusState1 = newNonAcceptingState ()
  let plusState2 = newNonAcceptingState ()
  let (sStateList, sTransitions, Start sStartState) = translateNFA s plusState2
  let states = plusState1::plusState2::sStateList
  let transitions = [(plusState1, Epsilon, sStartState)]@sTransitions@[(plusState2, Epsilon, plusState1); (plusState2, Epsilon, nextState)]
  (states, transitions, Start plusState1)

// Using that s? <=> (s | epsilon)
and questionNFA (s : Exp) (nextState : State) : NFATransInter =
  let questionStartState = newNonAcceptingState ()
  let questionEndState = newNonAcceptingState ()

  let (sStateList, sTransitions, Start sStartState) = translateNFA s questionEndState

  let states = [questionStartState]@sStateList@[questionEndState]
  let transitions = [ (questionStartState, Epsilon, sStartState)
                    ; (questionStartState, Epsilon, questionEndState)]
                    @ sTransitions
                    @ [(questionEndState, Epsilon, nextState)]
  (states, transitions, Start questionStartState)

and intervalsNFA (intervals : ValidInterval list) (nextState : State) : NFATransInter =
  // Make sure everything in intervalsNFA is either an interval or a char
  let state = newNonAcceptingState ()
  let transitions = List.fold (fun transitions interval ->
                                match interval with
                                  | SingleChar (c) -> (charTransition state nextState c)::transitions
                                  | Interval (c1, c2) -> (intervalTransitions state nextState c1 c2)@transitions
                                ) [] intervals
  ([state], transitions, Start state)


let regexToNFA (regex : Exp) : NFA =
  stateIDnum <- 0
  let endState = Accepting (StrId (if prefix <> "S" then prefix+"_END" else "END"))
  let (states, transitions, startState) = translateNFA regex endState

  let alphabet = (List.fold (fun acc (_, sym, _) -> Set.add sym acc) Set.empty transitions) |> Set.remove Epsilon |> Set.toList
  {
    Alphabet = alphabet
    States = states@[endState]
    Start = startState // the state needs to be in states
    AcceptingStates = [endState] // Needs to be a subset of States, only include accepting and include all accepting from states
    Transitions = transitions
  }

let regexToNFAWithPrefix (prefix_ : string) (regex : Exp) : NFA =
  prefix <- prefix_
  let res = regexToNFA regex
  prefix <- "S" // RESETTTING
  res