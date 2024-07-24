module FiniteAutomata

(*
What is implemented here:
- NFA (Only the datatype)
- DFA
- - Datatype
- - DFA "Chomper"
- - NFA to DFA transition
- - DFA minimizationxc
*)

type LexingStatus = Success | Fail of string

type NFASymbol =
  | NFASymbol of char
  | Epsilon
let makeNFASymbol c : NFASymbol = NFASymbol c 
type DFASymbol = Symbol of char
let makeDFASymbol c : DFASymbol = Symbol c
let NFASymboltoDFASymbol (sym : NFASymbol) : DFASymbol =
  match sym with
    | NFASymbol c -> makeDFASymbol c
    | Epsilon -> failwith "Epsilon is not a valid DFA symbol"

type StateIdentifier =
  | NumId of int
  | CharId of char
  | StrId of string

type State =
  | Accepting of StateIdentifier
  | NonAccepting of StateIdentifier

type StartState = // THIS WAS A MISTAKE!
  | Start of State

type NFATransitions = List<(State*NFASymbol*State)>

type NFA = {
  Alphabet: NFASymbol list
  States: State list
  Start: StartState // the state needs to be in states
  AcceptingStates: State list // Needs to be a subset of States, only include accepting and include all accepting from states
  Transitions: NFATransitions
}
let checkNFA (nfa : NFA) =
  // What do we need to check?
  // All AcceptingStates are actually accepting
  let allAcceptingStatesAccepting = List.fold (fun acc elem -> match elem with Accepting _ -> acc | NonAccepting _ -> false) true nfa.AcceptingStates
  if not allAcceptingStatesAccepting then
    printfn "All AcceptingStates were not accepting"
    false
  else // Continue

  // States contains all states mentioned in either Start, acceptingstates or tranisitions
  let start = match nfa.Start with Start s -> s
  let tranisitionsStates = List.fold (fun acc elem -> match elem with (s1, _, s2) -> s1::s2::acc) [] nfa.Transitions
  let mentionedStatesSet = Set.union (Set.union (set [start;]) (set nfa.AcceptingStates)) (set tranisitionsStates)
  let statesSet = set nfa.States
  let statesContainsAllStatesMentioned = Set.isSubset mentionedStatesSet statesSet
  if not statesContainsAllStatesMentioned then
    printfn "All states mentioned in either StartState, AcceptingStates or Transitions were not in States"
    false
  else // Continue

  // AcceptingStates should not be empty?
  if nfa.AcceptingStates.Length = 0 then
    printfn "AcceptingStates should not be empty"
    false
  else // Continue

  // No transitions use symbol not in alphabet
  let symbolsInTransitions = set (List.fold (fun acc elem -> match elem with (_, s, _) -> s::acc) [] nfa.Transitions)
  if Set.isSubset (Set.remove Epsilon symbolsInTransitions) (set nfa.Alphabet) then
    true
  else
    printfn "Symbol used in transition that was not in alphabet"
    false

let makeExampleNFA () =
  let s1 = NonAccepting (NumId 1)
  let s2 = NonAccepting (NumId 2)
  let s3 = NonAccepting (NumId 3)
  let s4 = Accepting (NumId 4)
  let x = makeNFASymbol 'x'
  let y = makeNFASymbol 'y'
  let z = makeNFASymbol 'z'
  let e = Epsilon
  {
    Alphabet = [x;y;z]
    States = [s1;s2;s3;s4]
    Start = Start s1
    AcceptingStates = [s4;]
    Transitions = [(s1, x, s2); (s1, x, s3); (s1, e, s4);
                   (s2, e, s1); (s2, z, s3);
                   (s3, y, s4);
                   (s4, z, s2)]
  }

type DFATransitions = Map<(State * DFASymbol), State>

type DFA = {
  Alphabet: DFASymbol list
  States: State list
  Start: StartState // the state needs to be in states
  AcceptingStates: State list // Needs to be a subset of States, only include accepting and include all accepting from states
  Transitions: DFATransitions
}

let checkDFA (dfa : DFA) =
  // What do we need to check?
  // All AcceptingStates are actually accepting
  let allAcceptingStatesAccepting = List.fold (fun acc elem -> match elem with Accepting _ -> acc | NonAccepting _ -> false) true dfa.AcceptingStates
  if not allAcceptingStatesAccepting then
    printfn "All AcceptingStates were not accepting"
    false
  else // Continue
  
  // States contains all states mentioned in either Start, acceptingstates or tranisitions
  let startState = match dfa.Start with Start s -> s
  let statesInTransitions = List.fold (fun acc  elem -> match elem with ((s1, _),s2) -> s1::s2::acc) [] (Map.toList dfa.Transitions)
  let mentionedStatesSet = Set.union (Set.union (set [startState;]) (set dfa.AcceptingStates)) (set statesInTransitions)
  let statesSet = set dfa.States
  let statesContainsAllStatesMentioned = Set.isSubset mentionedStatesSet statesSet
  if not statesContainsAllStatesMentioned then
    printfn "All states mentioned in either StartState, AcceptingStates or Transitions were not in States"
    false
  else

  // AcceptingStates should not be empty?
  if dfa.AcceptingStates.Length = 0 then
    printfn "AcceptingStates should not be empty"
    false
  else

  // No transitions use symbol not in alphabet (Except Epsilon)
  let symbolsInTransitions = set (List.fold (fun acc elem -> match elem with ((_, s), _) -> s::acc) [] (Map.toList dfa.Transitions))
  if Set.isSubset symbolsInTransitions (set dfa.Alphabet) then
    true
  else
    printfn "Symbol used in transition that was not in alphabet"
    false

let rec runDFA (curState : State) (dfa : DFA) (s : char list) : (State option) = // The resulting (accepting) state, if any.
  match s with
    | [] ->
      match curState with
        | Accepting st ->
          Some curState
        | NonAccepting st ->
          printfn "Reached end of input in NonAcceptingState"
          None
    | c :: cs ->
      match Map.tryFind (curState, Symbol c) dfa.Transitions with
        | Some st ->
          runDFA st dfa cs
        | None ->
          printfn "No %c transition on state %A" c curState
          None

let makeExampleDFA ()=
  let s1 = NonAccepting (NumId 1)
  let s2 = NonAccepting (NumId 2)
  let s3 = Accepting (NumId 3)
  {
    Alphabet = [Symbol 'a'; Symbol 'b']
    States = [s1;s2;s3]
    Start = Start s1
    AcceptingStates = [s3;]
    Transitions = Map.ofList [((s1, Symbol 'a'), s2);((s2, Symbol 'a'), s2);((s2, Symbol 'b'), s3);((s3, Symbol 'b'), s3)]
  }

let rec epsilonClosure (s : State) (nfa : NFA) (alreadyEncountered : Set<State>) =
  
  let epsilonTransitionsSet = (List.fold (fun acc elem ->
                                          match elem with
                                            | (s1, Epsilon, s2) when s1 = s -> s2::acc
                                            | _ -> acc)
                                        [] nfa.Transitions)
                              |> set
                              |> Set.union (Set.singleton s)
  if Set.isSubset epsilonTransitionsSet alreadyEncountered then // Set equation converged
    alreadyEncountered
  else // Do recursive epsilon closure for each of them.
    let alreadyEncountered = Set.union alreadyEncountered epsilonTransitionsSet
    Set.fold (fun acc s_ ->
                let ec = (epsilonClosure s_ nfa acc)
                (Set.union acc ec)
              )
              alreadyEncountered
              epsilonTransitionsSet

let NFAtoDFAWithStatesMap (nfa : NFA) =
  let startState = match nfa.Start with Start s -> s
  let emptySet : Set<State> = Set.empty
  let initialS = epsilonClosure startState nfa emptySet

  let isAccepting stateSet =
    Set.fold (fun acc state -> match state with
                                | NonAccepting _ -> acc
                                | Accepting _ -> true)
             false
             stateSet

  let makeState stateNum stateSet =
    if isAccepting stateSet then
      Accepting (StrId ("S"+(string stateNum)))
    else NonAccepting (StrId ("S"+(string stateNum)))

  // I need to add the epsilon closure somewhere
  let statesFromSymbol (s : State) (sym : NFASymbol) =
    List.filter (fun elem ->
                  match elem with
                    | (s1, sym1, s2) when (s = s1 && sym = sym1) -> true
                    | _ -> false)
                nfa.Transitions
    |> List.map (fun (_, _, s_) -> epsilonClosure s_ nfa Set.empty)
    |> List.fold Set.union Set.empty
  let statesFromSymbolStateSet (states : Set<State>) (sym : NFASymbol) =
    Set.fold (fun acc s ->
                Set.union acc (statesFromSymbol s sym))
              Set.empty
              states
    

  let startDFAstate = (makeState 1 initialS)
  let _NFAtoDFAmap : Map<Set<State>, State> = Map.empty |> Map.add initialS startDFAstate
  let checkedStatesDFAStates : Set<Set<State>> = Set.empty
  let uncheckedDFAStates : Set<Set<State>> = Set.singleton initialS
  let DFATransitions : Map<(Set<State>*DFASymbol), Set<State>> = Map.empty // The Set<State> need to be translated into the corresponding DFA state

  // So what is it we want to do?
  let rec accumulateNewStates unchecked checkedStates _NFAtoDFAmap transitions =
    // Go through each of the sets in unchecked
    match Set.toList unchecked with
      | stateSet :: sets ->
        let unchecked = (set sets)
        let checkedStates = Set.add stateSet checkedStates
        // For each set go through each symbol
        // Go through each symbol in alphabet and find transition (if exists)
        let (unchecked, transitions, _NFAtoDFAmap) =
            nfa.Alphabet
            |> List.fold (fun (unchecked, transitions, _NFAtoDFAmap) sym ->
                            let s = (statesFromSymbolStateSet stateSet sym)
                            if not (Set.isEmpty s) then
                              // If not in checkedStates , add it to uncheckedDFAStates (it is a set so it does not "matter" if it is already in it)
                              let unchecked =  if not (Set.contains s checkedStates) then Set.add s unchecked else unchecked
                              let _NFAtoDFAmap = match Map.tryFind s _NFAtoDFAmap with
                                                  | None ->
                                                    Map.add s (makeState ((Map.count _NFAtoDFAmap)+1) s) _NFAtoDFAmap
                                                  | Some _ -> _NFAtoDFAmap
                              // () // CURSED!!
                              // Add the transition from the state, to the found one on that symbol.
                              let transitions = Map.add (stateSet, (NFASymboltoDFASymbol sym)) s transitions

                              (unchecked, transitions, _NFAtoDFAmap)
                            else (unchecked, transitions, _NFAtoDFAmap)
                          ) (unchecked, transitions, _NFAtoDFAmap)
      
        accumulateNewStates unchecked checkedStates _NFAtoDFAmap transitions
      | [] -> (checkedStates, _NFAtoDFAmap, transitions)
  
  let (checkedStatesDFAStates, _NFAtoDFAmap, DFATransitions) = accumulateNewStates uncheckedDFAStates checkedStatesDFAStates _NFAtoDFAmap DFATransitions

  let actualDFAtransitions = Map.toList DFATransitions
                            |> List.map (fun ((ss1, sym), ss2) ->
                                         let s1 = match Map.tryFind ss1 _NFAtoDFAmap with Some s -> s | None -> failwith "Could not find stateset in DFAtoNFAmap1"
                                         let s2 = match Map.tryFind ss2 _NFAtoDFAmap with Some s -> s | None -> failwith "Could not find stateset in DFAtoNFAmap2"
                                         ((s1, sym), s2))
                            |> Map.ofList
  let actualDFAstates = Set.toList checkedStatesDFAStates
                        |> List.map (fun stateSet ->
                                      match Map.tryFind stateSet _NFAtoDFAmap with
                                        | Some s -> s
                                        | None -> failwith "Could not find stateset in DFAtoNFAmap3")
  let acceptingStates = List.filter (fun s -> match s with Accepting _ -> true | NonAccepting _ -> false) actualDFAstates
  let DFAalphabet = List.map NFASymboltoDFASymbol nfa.Alphabet
  let finalDFA = {
    Alphabet = DFAalphabet
    States = actualDFAstates
    Start = Start startDFAstate
    AcceptingStates = acceptingStates
    Transitions = actualDFAtransitions
  }
  (finalDFA, _NFAtoDFAmap)

let NFAtoDFA (nfa : NFA) =
  let (finalDFA, _) = NFAtoDFAWithStatesMap nfa
  finalDFA

let introduceDeadState (dfa : DFA) : DFA*State =
  // Making move function total
  let deadState = NonAccepting (StrId "DEAD") //This assumes that no other state in the DFA is named DEAD
  let newTransitions = List.fold (fun m s ->
                                    let missingSymbols = List.filter ( fun sym ->
                                                                        match Map.tryFind (s, sym) m with
                                                                          | Some _ -> false
                                                                          | None -> true
                                                                      ) dfa.Alphabet
                                    List.fold (fun m_ sym -> Map.add (s, sym) deadState m_) m missingSymbols
                                  ) dfa.Transitions dfa.States
  // ADDING DEAD STATE WITH ARROWS TO ITSELF
  let newTransitions = List.fold (fun m sym -> Map.add (deadState, sym) deadState m) newTransitions dfa.Alphabet
  ({dfa with States = deadState::dfa.States ; Transitions = newTransitions}, deadState)

type Group = {
  MinState: State // The state in the minimized DFA
  OrgStates: Set<State>
  Transitions: Map<(State*DFASymbol), Group>
}

let minimize (dfa : DFA) : DFA =
  // Making move function total
  let (dfa, deadState) = introduceDeadState dfa

  // Beginning minimization
  let mutable groupCount = 1
  let createGroup states =
    let accepting = Set.fold (fun b s -> match s with Accepting _ -> true | _ -> b) false states
    
    let id = NumId groupCount
    groupCount <- groupCount + 1
    {
      MinState = if accepting then Accepting id else NonAccepting id;
      OrgStates = states;
      Transitions = Map.empty
    }

  let g1 = createGroup ((Set.ofList dfa.States) - (Set.ofList dfa.AcceptingStates))
  let g2 = createGroup (Set.ofList dfa.AcceptingStates)
    
  let uncheckedGroups = [g1;g2]
  let checkedGroups = []

  let checkGroup group (groups : Group list)  : bool*Group =
    // Find groups transition
    let transitions = Set.fold (fun m s ->
        List.fold (fun m sym ->
                    // Since the move function is total we know that it will find it.
                    let toS = Map.find (s, sym) dfa.Transitions
                    // Find group that "toS" state is in.
                    let toGroup = List.find (fun g -> Set.contains toS g.OrgStates) groups
                    Map.add (s, sym) toGroup m
                  ) m dfa.Alphabet) group.Transitions group.OrgStates
    // Check transitions
    let rec listAllEqual l =
      match l with
        | [] -> true
        | [x] -> true
        | x1::x2::xs when not (x1 = x2) -> false
        | x1::x2::xs -> listAllEqual (x2::xs)
    //Map<(State*DFASymbol), Group>
    let transitionsList = Set.fold (fun l s ->
                                      let sGroups = List.fold (fun l sym -> (Map.find (s, sym) transitions)::l) [] dfa.Alphabet
                                      sGroups::l
                                    ) [] group.OrgStates
    

    ((listAllEqual transitionsList), {group with Transitions = transitions} )
  
  let splitGroup group : Group list =
    // Map<Group list, State list>
    let stateGroupMap : Map<Group list, State list> = Set.fold (fun m s ->
                                                                  let groupList = List.fold (fun l sym -> (Map.find (s, sym) group.Transitions)::l) [] dfa.Alphabet
                                                                  match Map.tryFind groupList m with
                                                                    | Some l -> Map.add groupList (s::l) m
                                                                    | None -> Map.add groupList [s] m
                                                                ) Map.empty group.OrgStates
    Seq.fold (fun l states -> (createGroup (Set.ofList states))::l) [] (Map.values stateGroupMap)
  
  let rec main uncheckedGroups checkedGroups =
    match uncheckedGroups with
      | g :: gs ->
        let (consistent, g) = checkGroup g (uncheckedGroups@checkedGroups)
        if consistent then
          main gs (g::checkedGroups)
        else
          main ((splitGroup g)@gs@checkedGroups) []
      | [] -> checkedGroups
  
  let finalGroups = main uncheckedGroups checkedGroups

  let finalDFA =
    
    let transitions = List.fold (fun m g ->
                                  List.fold (fun m sym ->
                                              Map.add (g.MinState, sym) ((Map.find ((Set.minElement g.OrgStates), sym) g.Transitions).MinState) m
                                            ) m dfa.Alphabet
                                ) Map.empty finalGroups
    let minStates = List.map (fun g -> g.MinState) finalGroups
    
    // Removing deadstate
    let deadGroup = (List.filter (fun g -> Set.contains deadState g.OrgStates) finalGroups)[0]
    let tranisitionsWithoutDeadState = Map.ofList (List.filter (fun ((s1, _),s2) -> (s1 <> deadGroup.MinState) && (s2 <> deadGroup.MinState)) (Map.toList transitions))
    let minStatesWithoutDeadState = List.filter (fun s -> s <> deadGroup.MinState) minStates

    let newStart = Start (List.find (fun g -> Set.contains (match dfa.Start with Start s -> s) g.OrgStates) finalGroups).MinState
    let accepting = List.filter (fun s -> match s with Accepting _ -> true | NonAccepting _ -> false) minStatesWithoutDeadState
    {
      Alphabet = dfa.Alphabet;
      States = minStatesWithoutDeadState;
      Start = newStart; // the state needs to be in states
      AcceptingStates = accepting; // Needs to be a subset of States, only include accepting and include all accepting from states
      Transitions = tranisitionsWithoutDeadState
    }
  finalDFA // REMEMBER TO REMOVE DEADSTATE!

