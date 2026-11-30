module CombLang.Eval

open CombLang.Core

// Голова списка — верхушка стека
type Stack = Item list

let rec evalProgram (dict: Map<string, Program>) (prog: Program) (stack: Stack) : Result<Stack, Error> =
  let rec go st = function
    | [] -> Ok st
    | item :: rest ->
        match step st item with
        | Ok st' -> go st' rest
        | Error e -> Error e
  and step st item =
    match item with
    | Int _ -> Ok (item :: st)
    | Quote _ -> Ok (item :: st)
    | Word w -> exec st w
  and exec st = function
    | "+" -> int2 "+" (+) st
    | "-" -> int2 "-" (-) st
    | "*" -> int2 "*" ( * ) st
    | "/" ->
      (match st with
      | Int b :: Int a :: _ when b = 0 -> Error DivByZero
      | Int b :: Int a :: r -> Ok (Int (a / b) :: r)
      | a :: b :: _ -> Error (BadOperand "/: ожидались два числа")
      | _ -> Error (StackUnderflow ("/", 2)))
    | "=" -> cmp2 "=" (=) st
    | "<" -> cmp2 "<" (<) st
    | ">" -> cmp2 ">" (>) st
    | "<=" -> cmp2 "<=" (<=) st
    | "dup" ->
        (match st with
         | x :: r -> Ok (x :: x :: r)
         | [] -> Error (StackUnderflow ("dup", 1)))
    | "swap" ->
        (match st with
         | x :: y :: r -> Ok (y :: x :: r)
         | _ -> Error (StackUnderflow ("swap", 2)))
    | "pop" ->
        (match st with
         | _ :: r -> Ok r
         | [] -> Error (StackUnderflow ("pop", 1)))
    | "rot" ->
        (match st with
         | x :: y :: z :: r -> Ok (z :: x :: y :: r)   // x y z → y z x
         | _ -> Error (StackUnderflow ("rot", 3)))
    | "i" ->
        (match st with
         | Quote q :: r -> evalProgram dict q r
         | _ -> Error (BadOperand "i: нужна квотация на верхушке"))
    | "dip" ->
        (match st with
         | Quote q :: x :: r ->
             (match evalProgram dict q r with
              | Ok s -> Ok (x :: s)
              | Error e -> Error e)
         | _ -> Error (BadOperand "dip: нужны значение и квотация"))
    | "ifte" ->
        (match st with
         | Quote c :: Quote e :: Quote t :: r ->
             (match evalProgram dict c r with
              | Ok (Int 0 :: r') -> evalProgram dict e r'   // 0 — ложь
              | Ok (Int _ :: r') -> evalProgram dict t r'   // ненулевое — истина
              | Ok _ -> Error (BadOperand "ifte: условие должно быть числом")
              | Error err -> Error err)
         | _ -> Error (BadOperand "ifte: нужны три квотации"))
    | "linrec" ->
        (match st with
         | Quote e2 :: Quote e1 :: Quote t :: Quote p :: r -> linrec dict p t e1 e2 r
         | _ -> Error (BadOperand "linrec: нужны четыре квотации"))
    | "y" ->
        (match st with
         | Quote q :: n :: r ->
             let self = Quote [ Quote q; Word "y" ]
             evalProgram dict q (self :: n :: r)
         | _ -> Error (BadOperand "y: нужны значение и квотация"))
    | w ->
        (match Map.tryFind w dict with
         | Some body -> evalProgram dict body st
         | None -> Error (UnknownWord w))
  and int2 name op = function
    | Int b :: Int a :: r -> Ok (Int (op a b) :: r)
    | a :: b :: _ -> Error (BadOperand (name + ": ожидались два числа"))
    | _ -> Error (StackUnderflow (name, 2))
  and cmp2 name op = function
      | Int b :: Int a :: r -> Ok (Int (if op a b then 1 else 0) :: r)
      | a :: b :: _ -> Error (BadOperand (name + ": ожидались два числа"))
      | _ -> Error (StackUnderflow (name, 2))
  and linrec dict p t e1 e2 (st: Stack) : Result<Stack, Error> =
    match evalProgram dict p st with
    | Ok (Int 0 :: _) ->
        (match evalProgram dict e1 st with
         | Error e -> Error e
         | Ok st1 ->
             match linrec dict p t e1 e2 st1 with
             | Error e -> Error e
             | Ok st2 -> evalProgram dict e2 st2)
    | Ok (Int _ :: _) -> evalProgram dict t st
    | Ok _ -> Error (BadOperand "linrec: тест должен дать число")
    | Error e -> Error e

  go stack prog
