module CombLang.Tests

open CombLang.Core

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
    check "tok: комментарий до конца строки не задевает следующую"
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
  ]
