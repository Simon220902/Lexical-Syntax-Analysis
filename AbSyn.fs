module AbSyn

type Position = int * int

type Exp =
    Star of Exp * Position
  | Plus of Exp * Position
  | Question of Exp * Position
  | Concat of Exp * Exp
  | Union of Exp * Exp * Position
  | Char of char * Position