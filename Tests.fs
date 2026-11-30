module CombLang.Tests

open CombLang.Core
open CombLang.Eval

let check (name: string) (actual: 'a) (expected: 'a) : string * string option =
  if actual = expected then (name, None)
  else (name, Some (sprintf "expected: %A\n     actual:   %A" expected actual))

let allTests : (string * string option) list =
  [
    // токенизатор
    check "tok: простая программа" (tokenize "3 4 +")
      (Ok [ TInt 3; TInt 4; TWord "+" ])
    check "tok: отрицательное число слитно" (tokenize "-5 3 - -5")
      (Ok [ TInt -5; TInt 3; TWord "-"; TInt -5 ])
    check "tok: скобки без пробелов" (tokenize "[dup] 5")
      (Ok [ TLBrack; TWord "dup"; TRBrack; TInt 5 ])
    check "tok: комментарий в конце строки" (tokenize "1 # no [brackets]\n2")
      (Ok [ TInt 1; TInt 2 ])
    check "tok: комментарий не задевает следующую строку" 
      (tokenize "[dup # comment\n1 -]")
      (Ok [ TLBrack; TWord "dup"; TInt 1; TWord "-"; TRBrack ])

    // парсер
    check "parse: квотация и i" (parse "5 [dup 1 -] i")
      (Ok { Defs = []; Main = [ Int 5; Quote [ Word "dup"; Int 1; Word "-" ]; Word "i" ] })
    check "parse: вложенные квотации" (parse "[[1] [2]]")
      (Ok { Defs = []; Main = [ Quote [ Quote [ Int 1 ]; Quote [ Int 2 ] ] ] })
    check "parse: три вложенных" (parse "[[1] [2] [3]]")
      (Ok { Defs = []; Main = [ Quote [ Quote [ Int 1 ]; Quote [ Int 2 ]; Quote [ Int 3 ] ] ] })
    check "parse: один элемент внутри вложенной" (parse "[[1]]")
      (Ok { Defs = []; Main = [ Quote [ Quote [ Int 1 ] ] ] })
    check "parse: пустая квотация легальна" (parse "[]")
      (Ok { Defs = []; Main = [ Quote [] ] })
    check "parse: незакрытая скобка" (parse "5 [") (Error (ParseError "unclosed ["))
    check "parse: незакрытая вложенная" (parse "[[1]") (Error (ParseError "unclosed ["))
    check "parse: лишняя закрывающая" (parse "5 ] 3") (Error (ParseError "unmatched ]"))
    check "parse: def внутри квотации" (parse "[def x = [1]]") (Error DefNotTopLevel)
    check "parse: def без квотации" (parse "def x = 5")
      (Error (ParseError "malformed def"))
    check "parse: def без =" (parse "def x [1]") (Error (ParseError "malformed def"))

    // def
    check "parse: def верхнего уровня" (parse "def sq = [dup *]\n5 sq")
      (Ok { Defs = [{ Name = "sq"; Body = [ Word "dup"; Word "*" ] }];
            Main = [ Int 5; Word "sq" ] })
    check "parse: многострочный def"
      (parse "def f = [\n  1 2 +\n]\n3 f")
      (Ok { Defs = [{ Name = "f"; Body = [ Int 1; Int 2; Word "+" ] }];
            Main = [ Int 3; Word "f" ] })

    // словарь
    check "dict: два определения"
      (buildDict [ { Name = "a"; Body = [ Int 1 ] }; { Name = "b"; Body = [ Int 2 ] } ])
      (Ok (Map [ ("a", [ Int 1 ]); ("b", [ Int 2 ]) ]))
    check "dict: повторное определение"
      (buildDict [ { Name = "a"; Body = [ Int 1 ] }; { Name = "a"; Body = [ Int 2 ] } ])
      (Error (Redefinition "a"))
    check "dict: конфликт с примитивом"
      (buildDict [ { Name = "dup"; Body = [ Word "swap" ] } ])
      (Error (Redefinition "dup"))

    // round-trip
    check "round-trip: sample"
      (let sample = parse "def sq = [dup *]\n5 sq"
       match sample with
       | Ok s -> parse (renderSource s)
       | Error e -> Error e)
      (parse "def sq = [dup *]\n5 sq")
    check "round-trip: facty"
      (let sample = parse "def facty = [[[pop pop 1] [dup 1 - rot i *] [swap dup 0 =] ifte] y]\n5 facty"
      match sample with
      | Ok s -> parse (renderSource s)
      | Error e -> Error e)
  (parse "def facty = [[[pop pop 1] [dup 1 - rot i *] [swap dup 0 =] ifte] y]\n5 facty")
  ]


// ---------- eval ----------

let runSrc (src: string) : Result<Stack, Error> =
  match parse src with
  | Error e -> Error e
  | Ok s ->
      match buildDict s.Defs with
      | Error e -> Error e
      | Ok dict -> evalProgram dict s.Main []

let evalTests =
  [
    check "eval: 3 4 +" (runSrc "3 4 +") (Ok [ Int 7 ])
    check "eval: 5 3 -" (runSrc "5 3 -") (Ok [ Int 2 ])
    check "eval: 7 2 /" (runSrc "7 2 /") (Ok [ Int 3 ])
    check "eval: отрицательный литерал в арифметике" (runSrc "2 -1 +") (Ok [ Int 1 ])
    check "eval: минус как слово" (runSrc "2 1 -") (Ok [ Int 1 ])
    check "eval: деление на ноль" (runSrc "5 0 /") (Error DivByZero)
    check "eval: dup" (runSrc "1 2 3 dup") (Ok [ Int 3; Int 3; Int 2; Int 1 ])
    check "eval: swap" (runSrc "1 2 3 swap") (Ok [ Int 2; Int 3; Int 1 ])
    check "eval: rot" (runSrc "1 2 3 rot") (Ok [ Int 1; Int 3; Int 2 ])
    check "eval: недостаток стека" (runSrc "1 +") (Error (StackUnderflow ("+", 2)))
    check "eval: неизвестное слово" (runSrc "x") (Error (UnknownWord "x"))
    check "eval: квотация как данные" (runSrc "5 [+ 1]") (Ok [Quote [ Word "+"; Int 1 ]; Int 5 ])
    check "eval: i выполняет квотацию" (runSrc "5 [1 +] i") (Ok [ Int 6 ])
    check "eval: dip сохраняет значение" 
      (runSrc "1 2 [3 +] dip") (Ok [ Int 2; Int 4 ])
    check "eval: ifte true-ветка" (runSrc "7 3 [+] [-] [1] ifte") (Ok [ Int 10 ])
    check "eval: ifte false-ветка" (runSrc "3 7 [+] [-] [0] ifte") (Ok [ Int -4 ])
    check "eval: ifte отрицательный флаг истинен" (runSrc "1 [5] [9] [0 -] ifte") (Ok [ Int 5 ])
    check "eval: факториал через linrec"
      (runSrc "5 [dup 0 =] [pop 1] [dup 1 -] [*] linrec") (Ok [ Int 120 ])
    check "eval: факториал 0"
      (runSrc "0 [dup 0 =] [pop 1] [dup 1 -] [*] linrec") (Ok [ Int 1 ])
    check "eval: факториал через y"
      (runSrc "5 [[pop pop 1] [dup 1 - rot i *] [swap dup 0 =] ifte] y") (Ok [ Int 120 ])
    check "eval: def + рекурсивное слово"
      (runSrc "def fact = [[dup 0 =] [pop 1] [dup 1 -] [*] linrec]\n5 fact") (Ok [ Int 120 ])
    check "eval: def с телом через y"
      (runSrc "def facty = [[[pop pop 1] [dup 1 - rot i *] [swap dup 0 =] ifte] y]\n5 facty") (Ok [ Int 120 ])
    check "eval: длина стека после ifte" (runSrc "7 3 [+] [-] [1] ifte dup") (Ok [ Int 10; Int 10 ])
  ]
  
