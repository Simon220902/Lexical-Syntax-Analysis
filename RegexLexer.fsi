
module RegexLexer
open System
open System.Text
open RegexParser
open FSharp.Text.Lexing;;/// Rule Token
val Token: lexbuf: LexBuffer<char> -> token
