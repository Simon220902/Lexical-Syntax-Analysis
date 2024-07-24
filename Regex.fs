module Regex

type Position = int * int

type ValidInterval =
  | SingleChar of char
  | Interval of char*char

type Exp =
    Star of Exp * Position
  | Plus of Exp * Position
  | Question of Exp * Position
  | Concat of Exp * Exp
  | Union of Exp * Exp * Position
  | Char of char * Position
  | Intervals of (ValidInterval list) * Position // The Exp can only be either char or interval (should probably split these into two :=O 