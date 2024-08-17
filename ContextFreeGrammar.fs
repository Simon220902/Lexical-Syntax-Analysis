module ContextFreeGrammar

type Symbol<'T, 'N when 'T : comparison and 'N : comparison> = Terminal of 'T | NonTerminal of 'N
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
    // SO I should basically generate a new map for each of the symbols (to check which start with the same thing? And if the lists are longer than one then generate a new nonterminal for it and the others we just use no prime
    let prefixMapList = Map.fold (fun prefixMapList nonterminal productions ->
                                                                      // Now we need to run through the productions and take the first thing out of their list and generate a map with them.
                                                                      (nonterminal,
                                                                      List.fold (fun m p ->
                                                                                  match p with
                                                                                    | [] -> m // THIS SHOULDN'T Be possible? (ADD EPSILON???)
                                                                                    | s :: ss ->
                                                                                      match Map.tryFind s m with
                                                                                        | Some v ->
                                                                                          Map.add s (ss :: v) m
                                                                                        | None ->
                                                                                          Map.add s [ss] m
                                                                                ) Map.empty productions) :: prefixMapList
                                                                      ) [] cfg.Productions
    // So now we need to introduce new non-terminals (i.e. of the prime type) for each of the 
    let addProduction m n p =
      match Map.tryFind n m with
        | Some ps -> Map.add n (p::ps) m
        | None -> Map.add n [p] m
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
    if cfg = cfg_ then
      cfg_
    else leftFactorizationStep cfg_
  leftFactorizationStep cfgPrimed