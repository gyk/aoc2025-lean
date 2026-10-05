import Std.Internal.Parsec.String

def welcomeMessage : String := "Welcome to AOC 2025!"

namespace Parser

open Std.Internal (Parsec)
open Std.Internal.Parsec
export Std.Internal.Parsec (eof many many1 satisfy)
export Std.Internal.Parsec.String (Parser digit skipChar ws)

def nat : Parser Nat := do
  let ds ← many1 digit
  return ds.foldl (init := 0) (λ acc c => acc * 10 + (c.toNat - '0'.toNat))

def natList : Parser (Array Nat) := do
  let first ← nat
  let rest ← many (skipChar ',' *> nat)
  return #[first] ++ rest

end Parser
