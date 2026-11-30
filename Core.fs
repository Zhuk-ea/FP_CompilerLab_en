module CombLang.Core

// ---------- Типы ----------

type Tok =
  | TInt of int
  | TWord of string
  | TLBrack
  | TRBrack

type Item =
  | Int of int
  | Word of string
  | Quote of Program

and Program = Item list

type Def = { Name: string; Body: Program }
type Source = { Defs: Def list; Main: Program }

type Error =
  | StackUnderflow of string * int   // слово, сколько операндов ждало
  | UnknownWord of string
  | DivByZero
  | Redefinition of string
  | DefNotTopLevel
  | ParseError of string
  | BadOperand of string 

let primitives =
  set [ "+"; "-"; "*"; "/"; "="; "<"; ">"; "<="
        "dup"; "swap"; "pop"; "rot"
        "i"; "dip"; "ifte"; "linrec"; "y"; "def" ]

// ---------- Токенизатор ----------

let tokenize (src: string) : Result<Tok list, Error> =
  let withoutComments =
    src.Split('\n')
    |> Array.map (fun line -> line.Split('#') |> Array.head)
    |> String.concat "\n"
  let raw =
    withoutComments
      .Replace("[", " [ ")
      .Replace("]", " ] ")
      .Split([| ' '; '\t'; '\r'; '\n' |], System.StringSplitOptions.RemoveEmptyEntries)
  raw
  |> Array.map (fun w ->
      match w with
      | "[" -> TLBrack
      | "]" -> TRBrack
      | _ ->
          match System.Int32.TryParse w with
          | true, n -> TInt n
          | _ -> TWord w)
  |> Array.toList
  |> Ok

// ---------- Парсер ----------

// Разбирает токены до `]` (съедая его). Пустой остаток или конец ввода — ошибка.
let rec parseUntilClose (toks: Tok list) : Result<Program * Tok list, Error> =
  match toks with
  | [] -> Error (ParseError "unclosed [")
  | TRBrack :: rest -> Ok ([], rest)
  | TLBrack :: rest ->
      match parseUntilClose rest with
      | Error e -> Error e
      | Ok (inner, rest') ->
          match parseUntilClose rest' with
          | Error e -> Error e
          | Ok (tail, rest'') -> Ok (Quote inner :: tail, rest'')
  | TInt n :: rest ->
      match parseUntilClose rest with
      | Ok (tail, r) -> Ok (Int n :: tail, r)
      | Error e -> Error e
  | TWord "def" :: _ -> Error DefNotTopLevel
  | TWord w :: rest ->
      match parseUntilClose rest with
      | Ok (tail, r) -> Ok (Word w :: tail, r)
      | Error e -> Error e

// Разбирает программу верхнего уровня: `]` без пары — ошибка.
let parseProgramTop (toks: Tok list) : Result<Program, Error> =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | TRBrack :: _ -> Error (ParseError "unmatched ]")
    | TLBrack :: rest ->
        match parseUntilClose rest with
        | Error e -> Error e
        | Ok (inner, rest') -> go (Quote inner :: acc) rest'
    | TInt n :: rest -> go (Int n :: acc) rest
    | TWord "def" :: _ -> Error DefNotTopLevel
    | TWord w :: rest -> go (Word w :: acc) rest
  go [] toks

// Ищет парную закрывающую скобку с учётом вложенности.
// rest вызывается ПОСЛЕ открывающей TLBrack.
let rec findMatching (depth: int) (acc: Tok list) (toks: Tok list) : Result<Tok list * Tok list, Error> =
  match toks with
  | [] -> Error (ParseError "unclosed [")
  | TLBrack :: r -> findMatching (depth + 1) (TLBrack :: acc) r
  | TRBrack :: r ->
      if depth = 0 then Ok (List.rev acc, r)
      else findMatching (depth - 1) (TRBrack :: acc) r
  | t :: r -> findMatching depth (t :: acc) r

let rec parseTop (defs: Def list) (main: Program) (toks: Tok list) : Result<Source, Error> =
  match toks with
  | [] -> Ok { Defs = List.rev defs; Main = List.rev main }
  | TWord "def" :: TWord name :: TWord "=" :: TLBrack :: rest ->
      match findMatching 0 [] rest with
      | Error e -> Error e
      | Ok (bodyToks, rest') ->
          match parseProgramTop bodyToks with
          | Error e -> Error e
          | Ok body -> parseTop ({ Name = name; Body = body } :: defs) main rest'
  | TWord "def" :: _ -> Error (ParseError "malformed def")
  | TLBrack :: rest ->
      match parseUntilClose rest with
      | Error e -> Error e
      | Ok (inner, rest') -> parseTop defs (Quote inner :: main) rest'
  | TRBrack :: _ -> Error (ParseError "unmatched ]")
  | TInt n :: rest -> parseTop defs (Int n :: main) rest
  | TWord w :: rest -> parseTop defs (Word w :: main) rest

let parse (src: string) : Result<Source, Error> =
  match tokenize src with
  | Error e -> Error e
  | Ok toks -> parseTop [] [] toks


// ---------- Словарь ----------

let buildDict (defs: Def list) : Result<Map<string, Program>, Error> =
  let rec go (d: Map<string, Program>) = function
    | [] -> Ok d
    | def :: rest ->
        if d.ContainsKey def.Name || Set.contains def.Name primitives then
          Error (Redefinition def.Name)
        else go (Map.add def.Name def.Body d) rest
  go Map.empty defs

// ---------- Pretty-printer ----------

let rec renderItem (item: Item) : string =
  match item with
  | Int n -> string n
  | Word w -> w
  | Quote p -> "[" + renderProgram p + "]"

and renderProgram (p: Program) : string =
  p |> List.map renderItem |> String.concat " "

let renderSource (s: Source) : string =
  let defLines =
    s.Defs
    |> List.map (fun d -> "def " + d.Name + " = [" + renderProgram d.Body + "]")
  (defLines @ [ renderProgram s.Main ])
  |> String.concat "\n"


let formatError = function
    | StackUnderflow (w, n) -> sprintf "недостаток стека: %s ждёт %d" w n
    | UnknownWord w         -> sprintf "неизвестное слово: %s" w
    | DivByZero             -> "деление на ноль"
    | Redefinition w        -> sprintf "переопределение: %s" w
    | DefNotTopLevel        -> "def допустим только на верхнем уровне"
    | ParseError msg        -> sprintf "ошибка разбора: %s" msg
    | BadOperand msg        -> sprintf "неверный операнд: %s" msg