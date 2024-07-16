
module Lexer
open System
open System.Text
open Parser
open FSharp.Text.Lexing;;/// Rule Token
val Token: lexbuf: LexBuffer<char> -> token
