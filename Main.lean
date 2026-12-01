import Export
open Lean

def main (args : List String) : IO Unit := do
  initSearchPath (← findSysroot)
  let (opts, args) := args.partition (fun s => s.startsWith "--" && s.length ≥ 3)
  let (imports, constants) := args.span (· != "--")
  let imports := imports.toArray.map fun mod => { module := Syntax.decodeNameLit ("`" ++ mod) |>.get! }
  let env ← importModules imports {}
  M.run env do
    let _ ← initState env opts
    let opt ← get
    let constants := do match constants.tail?, opt.renameLastToUnknown with
      | some cs, _ => cs.map fun c => Syntax.decodeNameLit ("`" ++ c) |>.get!
      | none, false    => env.constants.toList.map Prod.fst |>.filter (!·.isInternal)
      | _, true => panic! "a list of declarations isn't provided with --rename-last-to-unknown option"
    dumpMetadata
    if opt.renameLastToUnknown then
      modify ({· with nameToUnknown := constants.getLast!})
    for c in constants do
      modify (fun st => { st with noMDataExprs := {} })
      dumpConstant c
