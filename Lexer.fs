module Lexer
open FiniteAutomata
open RegexNFA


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
*)

type LexemeFunction<'T> =
  | FunctionNoArg of (unit -> 'T)
  | FunctionStrArg of (string -> 'T)

type LexemeDefinition<'T> = (string * LexemeFunction<'T>)  // The string should be a valid REGEX

type NFALexemeDefinition<'T> = (NFA * LexemeFunction<'T>)

//       combined DFA
// type Lexer<'T> = (DFA * )

// let makeLexerDFA ()

