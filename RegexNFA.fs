module RegexNFA

open AbSyn
open FiniteAutomata

let mutable stateIDnum = 0
let newStateName () =
  stateIDnum <- stateIDnum + 1
  "S"+(string stateIDnum)

// NFA Translation Intermediate
type NFATransInter = (State list) * NFATransitions * StartState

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

and charNFA (c : char) (nextState : State) : NFATransInter =
  let state = NonAccepting (StrId (newStateName ()))
  ([state], [(state, NFASymbol c, nextState)], Start state)

and concatNFA (s : Exp) (t : Exp) (nextState : State) : NFATransInter =
  let (tStateList, tTransitions, Start tStartState) = translateNFA t nextState
  let (sStateList, sTransitions, sStart) = translateNFA s tStartState
  (sStateList@tStateList, sTransitions@tTransitions, sStart)

and unionNFA (s : Exp) (t : Exp) (nextState : State) : NFATransInter =
  let unionStartState = NonAccepting (StrId (newStateName ()))
  let unionEndState = NonAccepting (StrId (newStateName ()))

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
  let starState = NonAccepting (StrId (newStateName ()))
  let (sStateList, sTransitions, Start sStartState) = translateNFA s starState
  (starState::sStateList, [(starState, Epsilon, sStartState)]@sTransitions@[(starState, Epsilon, nextState)], Start starState)

// Using the optimized expression from p. 11 in Introduction to Compiler Design by Torben Mogensen
and plusNFA (s : Exp) (nextState : State) : NFATransInter =
  let plusState1 = NonAccepting (StrId (newStateName ()))
  let plusState2 = NonAccepting (StrId (newStateName ()))
  let (sStateList, sTransitions, Start sStartState) = translateNFA s plusState2
  let states = plusState1::plusState2::sStateList
  let transitions = [(plusState1, Epsilon, sStartState)]@sTransitions@[(plusState2, Epsilon, plusState1); (plusState2, Epsilon, nextState)]
  (states, transitions, Start plusState1)

// Using that s? <=> (s | epsilon)
and questionNFA (s : Exp) (nextState : State) : NFATransInter =
  let questionStartState = NonAccepting (StrId (newStateName ()))
  let questionEndState = NonAccepting (StrId (newStateName ()))

  let (sStateList, sTransitions, Start sStartState) = translateNFA s questionEndState

  let states = [questionStartState]@sStateList@[questionEndState]
  let transitions = [ (questionStartState, Epsilon, sStartState)
                    ; (questionStartState, Epsilon, questionEndState)]
                    @ sTransitions
                    @ [(questionEndState, Epsilon, nextState)]
  (states, transitions, Start questionStartState)


let regexToNFA (regex : Exp) : NFA =
  let endState = Accepting (StrId "END")
  let (states, transitions, startState) = translateNFA regex endState
  let alphabet = (List.fold (fun acc (_, sym, _) -> Set.add sym acc) Set.empty transitions) |> Set.remove Epsilon |> Set.toList
  {
    Alphabet = alphabet
    States = states
    Start = startState // the state needs to be in states
    AcceptingStates = [endState] // Needs to be a subset of States, only include accepting and include all accepting from states
    Transitions = transitions
  }