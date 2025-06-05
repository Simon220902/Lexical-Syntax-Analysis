module ContextFreeGrammar

type Symbol<'T, 'N when 'T : comparison and 'N : comparison> = Terminal of 'T | NonTerminal of 'N | Epsilon // THIS SHOULD NOT HAVE THE POSSIBILITY OF BEING AN EPSILON (only the RHS of a production can be either a ((nonempty) list of symbols or an epsilon))
type CFG<'T, 'N when 'T : comparison and 'N : comparison> = {
    Alphabet : Set<'T>
    NonTerminals : Set<'N>
    StartSymbol : 'N
    Productions : Map<'N, (Symbol<'T, 'N> list) list>
}
let prettyPrintProductions productionMap =
  Map.iter (fun n productions ->
            List.iter (fun production ->
                        printfn "%A -> %A" n production
                      ) productions
           ) productionMap

// Eliminate left recursion
// Left recursion: when a nonterminal reproduces itself on the left-hand side of its production,
// 	directly: X -> Xa | b
// 	or indirectly: X =>* Xa
// gives the problem: First(b) ⊆ First(X) ⊆ First(Xa) (hence, both productions of X, namely Xa and b have b as prefix.)

// Rewrite grammar to avoid left recursion:
// 	X -> bX’
// X’ -> aX’ | ϵ
// ! A SINGLE STEP OF LEFT-RECURSION MIGHT INTRODUCE NEW IDENTICAL PREFIXES ONE MAY THEREFORE NEED TO REWRITE MULTIPLE TIMES !
// Indirect left recursion
// X1 -> X2a1, …, Xk -> X1ak OR/AND
// Y -> aYb where a is Nullable.
// Solved by systematically rewriting grammar to make left-recursion direct, then apply the above. (SHOULD BE OUT OF SCOPE THOUG!)
// If multiple left-recursive productions:
// X -> Xa1 | … | Xam | b1 | … | bn
// rewrite it to
// 	X -> b1X’ | … | bnX’
// 	X’ -> a1X’ | … | amX’ | ϵ

// -	Nullable(ϵ)		= true
// -	Nullable(a)		= false
// -	Nullable(ab)	= Nullable(a) ∧ Nullable(b), a,b ∈ (⅀ ∪ N )*
// -	Nullablle(N)	= Nullable(a1) ∨ … ∨ Nullable(an), for all productions of N of form N -> ai, i ∈ {1…n}

let nullableMap (cfg : CFG<'T, 'N>) : Map<'N, bool> =
  // So here we want to make nullable but with memoization
  let rec nullable (m : Map<'N, bool>) (p : Symbol<'T, 'N> list) : Map<'N, bool>*bool =
    match p with
      | [ Epsilon ] -> (m, true)
      | [ Terminal _ ] -> (m, false)
      | [ NonTerminal N ] ->
        match Map.tryFind N m with
          | Some b -> (m, b)
          | None ->
            let (m_,b_) = List.fold ( fun (m, b) p ->
                                        if b then (m, b)
                                        else
                                          nullable m p
                                    ) (m, false) cfg.Productions[N] // THIS WILL FAIL IF N HAS NO PRODUCTIONS BUT THAT IS PROBABLY ALRIGHT
            ((Map.add N b_ m_), b_)
      | s :: ss ->
        let (m_, b_) = nullable m [s]
        let (m__, b__) = nullable m_ ss
        (m__, b_&&b__)
      | _ -> failwith (sprintf "UNEXPECTED CASE IN NULLABLE! VALUE WAS %A" p)
  // Start by finding all productions with ONLY Epsilon and set them to true in the map.
  // This is necessary to avoid infinite recursion.
  let m = Map.map (fun n ps ->
                    // Go through all its productions and if there is a production only with epsilon then set it to true
                    List.fold (fun b p ->
                                if b then b
                                else
                                  match p with
                                    | [Epsilon] -> true
                                    | _ -> false
                              ) false ps
                  ) cfg.Productions

  // Now we apply it to all the nonterminals
  List.fold (fun m p ->
              let (m_, b) = nullable m p
              m_
  ) m (List.map (fun n -> [NonTerminal n]) (Set.toList cfg.NonTerminals))

// -	First(ϵ)	= Ø
// -	First(a)	= {a}
// -	First(ab)	= First(a) ∪ First(b),	if Nullable(a)
//   First(a), 		otherwise 
// -	First(N)	= First(a1) ∪ … ∪ First(an),
//   for all productions of N of form N -> ai, i ∈ {1…n}

let firstMap (cfg : CFG<'T, 'N>) (nullableMap : Map<'N, bool>) : Map<'N, Set<'T>> =
  let nullable (s : Symbol<'T, 'N>) : bool =
    match s with
      | Epsilon -> true
      | Terminal _ -> false
      | NonTerminal n ->
        match Map.tryFind n nullableMap with
          | Some b -> b
          | None -> failwith (sprintf "NonTerminal %A was not in nullable map." n)
  let rec first (m : Map<'N, Set<'T>>) (p : Symbol<'T, 'N> list) : Map<'N, Set<'T>>*Set<'T> =
    match p with
      | [ Epsilon ] -> (m, Set.empty)
      | [ Terminal t ] -> (m, Set.singleton t)
      | [ NonTerminal N ] ->
        match Map.tryFind N cfg.Productions with
          | Some ps ->
            let (m_, f) = List.fold (fun (m, s) p ->
                                      let (m_, f_) = first m p
                                      (m_, (Set.union s f_))
                                    ) (m, Set.empty) ps
            ((Map.add N f m_), f)
          | None -> failwith (sprintf "No productions for NonTerminal %A" N)
      | s::ss ->
        if nullable s then
          let (m_, f_) = first m [s]
          let (m__, f__) = first m_ ss
          (m__, (Set.union f_ f__))
        else
          first m [s]
      | _ -> failwith (sprintf "Unexpected production in first set %A" p)
  List.fold (fun m p ->
              let (m_, _) = first m p
              m_
            ) Map.empty (List.map (fun n -> [ NonTerminal n ]) (Set.toList cfg.NonTerminals))


// For each X ∈ N, consider all productions Y -> aXb and generate:
// -	First(b) ⊆ Follow(X)
// -	Follow(Y) ⊆ Follow(X) if Nullable(b) (b can also be ϵ if X is last symbol)
// Optimization: Non-informative constraints can be omitted:
// -	First(ϵ) ⊆ Follow(X)
// -	Follow(X) ⊆ Follow(X)
// THE FOLLOWMAP FUNCTION ASSUMES THAT THE EXTRA RULE S' -> S$ has already been added
let followMap (cfg : CFG<'T,'N>) (nullableMap : Map<'N, bool>) (firstMap : Map<'N, Set<'T>>) : Map<'N, Set<'T>> =
  let rec nullable (p : Symbol<'T,'N> list) =
    match p with
      | [] -> true
      | [ Epsilon ] -> true
      | [ Terminal _ ] -> false
      | [ NonTerminal N ] ->
        match Map.tryFind N nullableMap with
          | Some b -> b
          | None -> failwith (sprintf "Expected nullable map to be computed for nonterminal %A." N)
      | s :: ss -> (nullable [s]) && (nullable ss)
  let rec first (p : Symbol<'T,'N> list) =
    match p with
      | [] | [ Epsilon ] -> Set.empty
      | [ Terminal t ] -> Set.singleton t
      | [ NonTerminal N ] ->
        match Map.tryFind N firstMap with
          | Some f -> f
          | None -> failwith (sprintf "Expected first map to be computed for nonterminal %A." N)
      | s :: ss ->
        if nullable [s] then
          Set.union (first [s]) (first ss)
        else (first [s])
  // Go through all of the productions. Each time you find a nonterminal on the RHS add it.      (X, Y) For some Y -> aXb (with regards to the second type of constraint)
  let rec seedAndConstraints (m : Map<'N, Set<'T>>) (constraints : Set<'N*'N>) (Y : 'N) (p : Symbol<'T, 'N> list) : Map<'N, Set<'T>>*Set<'N*'N> =
    match p with
      | (Epsilon) :: ss
      | (Terminal _) :: ss -> seedAndConstraints m constraints Y ss
      | (NonTerminal X) :: ss ->
        let m_ = match Map.tryFind X m with Some s -> Map.add X (Set.union s (first ss)) m | None -> Map.add X (first ss) m
        let constraints = if (nullable ss) && X <> Y then Set.add (X, Y) constraints else constraints
        seedAndConstraints m_ constraints Y ss
      | [] -> (m, constraints)
  let (seed, constraints) = Map.fold ( fun (m, c) Y ps ->
                                        List.fold (fun (m, c) p -> seedAndConstraints m c Y p) (m, c) ps
                                     ) (Map.empty, Set.empty) cfg.Productions
  let propagate (m : Map<'N, Set<'T>>) (constraints : Set<'N*'N>) : Map<'N, Set<'T>> =
    // The constrains are on the form (X, Y) so we need to set Follow(X) <- Follow(X) union Follow(Y) [! THIS MAY MEAN THAT WE NEED TO MAKE SURE THAT FOR ALL NONTERMINALS THERE IS AT LEAST AN EMPTY SET IN THE SEED!]
    Set.fold (fun m (X, Y) ->
                let followX = match Map.tryFind X m with Some s -> s | None -> Set.empty
                let followY = match Map.tryFind Y m with Some s -> s | None -> Set.empty
                Map.add X (Set.union followX followY) m
             ) m constraints
  let rec propagateFull (m : Map<'N, Set<'T>>) : Map<'N, Set<'T>> =
    let m_ = propagate m constraints
    if m = m_ then m_
    else propagateFull m_
  propagateFull seed

// Look-ahead set of a grammar production X -> a is:
// 	la(X -> a)	= First(a),			if not Nullable(a)
// 			  First(a) ∪ Follow(X)	if Nullable(a)
// ! MAKE SURE that look-ahead sets for a nonterminal are pairwise disjoint (I.e. do not contain any of the same terminals if not it is not LL(1) parseable. Depending on task try disambiguating grammar !
let lookaheadMap (cfg : CFG<'T, 'N>) nullableMap firstMap followMap : Map<'N, (Symbol<'T,'N> list * Set<'T>) list> =
  let rec nullable (p : Symbol<'T,'N> list) =
    match p with
      | [] -> true
      | [ Epsilon ] -> true
      | [ Terminal _ ] -> false
      | [ NonTerminal N ] ->
        match Map.tryFind N nullableMap with
          | Some b -> b
          | None -> failwith (sprintf "Expected nullable map to be computed for nonterminal %A." N)
      | s :: ss -> (nullable [s]) && (nullable ss)
  let rec first (p : Symbol<'T,'N> list) =
    match p with
      | [] | [ Epsilon ] -> Set.empty
      | [ Terminal t ] -> Set.singleton t
      | [ NonTerminal N ] ->
        match Map.tryFind N firstMap with
          | Some f -> f
          | None -> failwith (sprintf "Expected first map to be computed for nonterminal %A." N)
      | s :: ss ->
        if nullable [s] then
          Set.union (first [s]) (first ss)
        else (first [s])
  let follow (N : 'N) : Set<'T> =
    match Map.tryFind N followMap with
      | Some s -> s
      | None -> failwith (sprintf "Could not find NonTerminal %A in followMap" N)
  Map.map (fun X ps ->
            List.map ( fun p ->
                          if nullable p then
                            (p, (Set.union (first p) (follow X)))
                          else (p, (first p))
                     ) ps
          ) cfg.Productions
let disjointLookaheadMap (m : Map<'N, (Symbol<'T,'N> list * Set<'T>) list>) : bool =
  let disjointProductions (ps : ((Symbol<'T,'N> list) * Set<'T>) list) : bool =
    let disjoint s1 s2 = Set.isEmpty (Set.intersect s1 s2)
    List.fold (fun (b, s) (p, s_) ->
                if disjoint s s_ then
                  (b, (Set.union s s_))
                else (false, (Set.union s s_))
              ) (true, Set.empty) ps
    |> fst
  Map.fold (fun b X psets ->
              if not (disjointProductions psets) then
                printfn "NonTerminal %A look-ahead sets are not disjoint" X
                false
              else b
           ) true m

// Left factorization
// If several productions of the same nonterminal have identical prefixes
// 	X -> ab | ac | d
// then in order to disambiguate them, the required look-ahead must be longer than the common prefix a!
// Solution: Left-factorization (rewrite the common-factor prodcutions by introducing a new nonterminal to derive their suffixes)
// 	X -> aY | d
// 	Y -> b | c

type Prime<'N> = NoPrime of 'N | Prime of ('N * int)

let leftFactorization (cfg : CFG<'T, 'N>) : CFG<'T, Prime<'N>> =
  // First make all Nonterminal Primes (i.e. NoPrime)
  let cfgPrimed : CFG<'T, Prime<'N>> = {
                                          Alphabet = cfg.Alphabet;
                                          NonTerminals = Set.map (fun n -> NoPrime n) cfg.NonTerminals;
                                          StartSymbol = NoPrime cfg.StartSymbol;
                                          Productions = (Map.toList cfg.Productions)
                                                        |> List.map (fun (nt, plst) ->
                                                                      let primeSymbol s = match s with
                                                                                            | NonTerminal n -> NonTerminal (NoPrime n)
                                                                                            | Terminal t -> Terminal t
                                                                                            | Epsilon -> Epsilon
                                                                      let primedProductions = List.map (List.map primeSymbol) plst
                                                                      (NoPrime nt, primedProductions)
                                                                    )
                                                        |> Map.ofList
                                       }

  // TODO Make one big recursive helper which takes a CFG<'T, Primes<'N>> and gives back a CFG<'T, Primes<'N>>.
  //      Exactly how it should check that there has been a change idk but it doesn't really matter. Either by checking whether it is equal to the input cfg or?
  // For each LHS nonterminal find all that have the same prefix
  let mutable i = 1
  let newPrime  (n : Prime<'N>) : Prime<'N> =
    let n_ = match n with
                    | NoPrime n_ ->
                      Prime (n_, i)
                    | Prime (n_, _) -> Prime (n_, i)
    i <- i + 1
    n_
  let rec leftFactorizationStep (cfg : CFG<'T, Prime<'N>>) : CFG<'T, Prime<'N>> =
    let cfg_ = cfg // WE check whether this has changed, if not we return else we do another round? (A bit dangerous)
    let addProduction m n p =
      // if p = [] then printfn "!!!!!PRODUCTION WAS EMPTY!!!!!"
      match Map.tryFind n m with
        | Some ps -> Map.add n (p::ps) m
        | None -> Map.add n [p] m
    // SO I should basically generate a new map for each of the symbols (to check which start with the same thing? And if the lists are longer than one then generate a new nonterminal for it and the others we just use no prime
    let prefixMapList = Map.fold (fun prefixMapList nonterminal productions ->
                                                                      // Now we need to run through the productions and take the first thing out of their list and generate a map with them.
                                                                      (nonterminal,
                                                                      List.fold (fun m p ->
                                                                                  match p with
                                                                                    | [] ->
                                                                                      match Map.tryFind Epsilon m with // I AM NOT FULLY CERTAIN THIS IS RIGHT? :O Though on the IPS 2023 example it seems to be right.
                                                                                        | Some v -> m
                                                                                        | None ->
                                                                                          Map.add Epsilon [[]] m
                                                                                    | s :: ss ->
                                                                                      match Map.tryFind s m with
                                                                                        | Some v ->
                                                                                          Map.add s (ss :: v) m
                                                                                        | None ->
                                                                                          Map.add s [ss] m
                                                                                ) Map.empty productions) :: prefixMapList
                                                                      ) [] cfg.Productions
    printfn "PREFIX MAP LIST:\n%A" prefixMapList

    // So now we need to introduce new non-terminals (i.e. of the prime type) for each of the 
    let folder (newNs, newPs) (n, prefixmap) =
      Map.fold (fun (newNs, newPs) (prefix : Symbol<'T, Prime<'N>>) (postfixes : Symbol<'T, Prime<'N>> list list) ->
                  match postfixes with
                    | [] -> (newNs, (addProduction newPs n [prefix]))
                    | p::[] -> (newNs, (addProduction newPs n (prefix::p)))
                    | _ ->
                      let n_ = newPrime n
                      let newNs = Set.add n_ newNs
                      let newPs = addProduction newPs n [prefix; NonTerminal n_]
                      // now we need to add all the new productions from n_ to the postfixes.
                      let newPs = List.fold (fun newPs p -> addProduction newPs n_ p) newPs postfixes
                      (newNs, newPs)
               ) (newNs, newPs) prefixmap

    let (newNonTerminals, newProductions) = List.fold folder (Set.empty, Map.empty) prefixMapList
    let cfg_ = { cfg_ with
                                    NonTerminals = Set.union cfg.NonTerminals newNonTerminals;
                                    Productions = newProductions;
                                  }
    printfn "CFG FOR THIS ITERATION:\n%A" cfg_
    if cfg = cfg_ then
      cfg_
    else leftFactorizationStep cfg_
  leftFactorizationStep cfgPrimed

let epsilonFree (cfg : CFG<'T, 'N>) : CFG<'T, 'N> =
  // IDEA: For each nullable non-terminal, replace all productions in which they are with one where they are not until it converges
  // (i.e. you are not adding any new ones (solves the superset issue where two nullable nonterminals are in the same RHS of a production.
  // Afterwards remove all the epsilon rules.
  let nullableNonterminals = Map.filter (fun n b -> b) (nullableMap cfg) |> Map.fold (fun l n b -> n :: l) [] |> Set.ofList
  let productionsSet = Map.map (fun N ps -> Set.ofList ps) cfg.Productions

  let addNewRules (productions : Map<'N, Set<(Symbol<'T, 'N> list)>>) : Map<'N, Set<(Symbol<'T, 'N> list)>> =
    let rec generateNewRulesForProduction (s : Set<(Symbol<'T, 'N> list)>) (prevss : Symbol<'T, 'N> list) (p : Symbol<'T, 'N> list) =
      match p with
        | [] -> s
        | NonTerminal n :: ss ->
          let s = if Set.contains n nullableNonterminals then Set.add (prevss@ss) s else s
          generateNewRulesForProduction s (prevss@[NonTerminal n]) ss
        | s_::ss ->
          generateNewRulesForProduction s (prevss@[s_]) ss
        
      
    Map.map (fun X ps ->
                let ps_ = Set.fold (fun s p ->
                                      generateNewRulesForProduction s [] p
                                   ) ps ps
                ps_
             ) productions
  
  let rec addNewRulesTillConvergence (productions : Map<'N, Set<(Symbol<'T, 'N> list)>>) : Map<'N, Set<(Symbol<'T, 'N> list)>> =
    let newProductions = addNewRules productions
    if newProductions = productions then newProductions
    else addNewRulesTillConvergence newProductions
  
  let newProductions = Map.map (fun X ps -> Set.remove [Epsilon] ps) (addNewRulesTillConvergence productionsSet) |> Map.map (fun X ps -> Set.toList ps) 
  // The call needs to be recursive and the epsilon productions need to be eliminated.
  {cfg with Productions = newProductions}

// Single productions A -> B. A cycle (will then be) A =>^* A 
let removeCycles (cfg : CFG<'T, 'N>) : CFG<'T, 'N> =
  // The returned map will be of NonTerminals which have cycles where the set will contain Y in X -> ... -> Y -> X. (I.e. the last step of a cycle)
  let identifyCycles (cfg : CFG<'T,'N>) : Map<'N, Set<'N>> =
    let rec identifyCycleHelper (curPosCycle : 'N) (m : Map<'N, Set<'N>>) (X : 'N) (ps : (Symbol<'T, 'N> list) list) =
      match ps with
        | [] -> m
        | [NonTerminal Y]::ps ->
          printfn "%A -> %A | POS CYCLES: %A" X Y curPosCycle
          if Y = curPosCycle then
            Map.add Y (match Map.tryFind Y m with
                        | Some s -> (Set.add X s)
                        | None -> (Set.singleton X)) m
          else
            let m_ = identifyCycleHelper curPosCycle m X ps
            let m__ = identifyCycleHelper curPosCycle m_ Y (Map.find Y cfg.Productions)
            m__
          // Here I don't know whether the recursive call should be on the productions for Y or just the rest or both? (And in that case in which order)
        | p::ps ->
          identifyCycleHelper curPosCycle m X ps
    Set.fold (fun m X -> identifyCycleHelper X m X (Map.find X cfg.Productions)) Map.empty cfg.NonTerminals 
  printfn "CYCLES: %A" (identifyCycles cfg)
  // Replace single production at "last-step" with that of the Single-step NonTerminal (Except for the next step in the line of course.)
  cfg
