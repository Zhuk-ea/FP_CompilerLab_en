module CombLang.Main

open CombLang.Core
open CombLang.Tests

[<EntryPoint>]
let main _ =
  allTests
  |> List.iter (fun (name, result) ->
      match result with
      | None -> printfn "OK   %s" name
      | Some msg -> printfn "FAIL %s\n     %s" name msg)
  let failed = allTests |> List.filter (fun (_, r) -> r.IsSome) |> List.length
  printfn "\n%d/%d passed" (allTests.Length - failed) allTests.Length
  if failed > 0 then exit 1 else 0
