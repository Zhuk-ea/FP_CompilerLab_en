module CombLang.Main

open CombLang.Core
open CombLang.Eval
open CombLang.Tests

let printStack (st: Stack) : string =
  "[" + (st |> List.rev |> renderProgram) + "]"

let rec repl (dict: Map<string, Program>) (pending: string option) : unit =
  if pending.IsNone then printf "> " else printf "  ... "
  match System.Console.ReadLine() with
  | null -> ()
  | line ->
      let text = match pending with Some p -> p + "\n" + line | None -> line
      match tokenize text with
      | Error e -> printfn "parse error: %A" e; repl dict None
      | Ok toks ->
          let opens = toks |> List.filter (function TLBrack -> true | _ -> false) |> List.length
          let closes = toks |> List.filter (function TRBrack -> true | _ -> false) |> List.length
          if opens > closes then
            repl dict (Some text)
          else
            match parse text with
            | Error e -> printfn "parse error: %A" e; repl dict None
            | Ok src ->
                let conflict =
                    src.Defs
                    |> List.tryFind (fun d ->
                        dict.ContainsKey d.Name || Set.contains d.Name primitives)
                match conflict with
                | Some d ->
                    printfn "error: Redefinition \"%s\"" d.Name
                    repl dict None
                | None ->
                    match buildDict src.Defs with
                    | Error e -> printfn "error: %s" (formatError e); repl dict None
                    | Ok dict' ->
                        let merged = Map.fold (fun acc k v -> Map.add k v acc) dict dict'
                        match evalProgram merged src.Main [] with
                        | Ok st ->
                            if src.Main <> [] then printfn "%s" (printStack st)
                            repl merged None
                        | Error e -> printfn "error: %s" (formatError e); repl merged None

let runTests () : int =
    let allTestsCombined = allTests @ evalTests
    allTestsCombined
    |> List.iter (fun (name, result) ->
        match result with
        | None -> printfn "OK   %s" name
        | Some msg -> printfn "FAIL %s\n     %s" name msg)
    let failed = allTestsCombined |> List.filter (fun (_, r) -> r.IsSome) |> List.length
    printfn "\n%d/%d passed" (allTestsCombined.Length - failed) allTestsCombined.Length
    if failed > 0 then 1 else 0

let runFile (path: string) : int =
    if not (System.IO.File.Exists path) then
        printfn "file not found: %s" path
        1
    else
        match System.IO.File.ReadAllText path |> parse with
        | Error e ->
            printfn "error: %s" (formatError e)
            1
        | Ok src ->
            match buildDict src.Defs with
            | Error e ->
                printfn "error: %s" (formatError e)
                1
            | Ok dict ->
                match evalProgram dict src.Main [] with
                | Ok st ->
                    if st <> [] then printfn "%s" (printStack st)
                    0
                | Error e ->
                    printfn "error: %s" (formatError e)
                    1

[<EntryPoint>]
let main argv =
    match argv with
    | [| "--test" |] -> runTests ()
    | [| path |]     -> runFile path
    | _ ->
        repl Map.empty None
        0
