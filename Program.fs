open FiniteAutomata

let result = FiniteAutomata.readString FiniteAutomata.example FiniteAutomata.S0 (Seq.toList "aab")
printfn "%A" result