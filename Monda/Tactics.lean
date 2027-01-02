import Lean
import Monda.Machine

namespace Monda

declare_syntax_cat cell

syntax "%" num   : cell
syntax (name := cellName) "%" ident : cell

syntax "#inst " sepBy(cell, ", ") " := " ident term:max (cell)* : term

def cellSlot : Lean.TSyntax `cell → Lean.MacroM (Lean.TSyntax `term)
  | `(cell| % $slot:num)   => `(⟨$slot, by decide⟩)
  | `(cell| % $name:ident) => Lean.Macro.throwErrorAt name "cell names are only allowed inside #fn"
  | _                      => Lean.Macro.throwUnsupported


macro_rules
  | `(#inst $[$outs:cell],* := $i:ident $p $[$inps:cell]*) => do
    let instr := Lean.mkIdentFrom i (`Instruction ++ i.getId)
    let outs ← outs.mapM cellSlot
    let inps ← inps.mapM cellSlot
    `(Stmt.op ⟨⟨$instr, $p, [$inps,*], [$outs,*]⟩, by decide⟩)


declare_syntax_cat literal

syntax num     : literal
syntax "-" num : literal

def literalTerm : Lean.TSyntax `literal → Lean.MacroM (Lean.TSyntax `term)
  | `(literal| $number:num)  => `($number)
  | `(literal| -$number:num) => `(-$number)
  | _                        => Lean.Macro.throwUnsupported


syntax (name := setStmt) "#inst " cell " := " &"set " term:max ", " literal : term

macro_rules
  | `(#inst $out:cell := set $ty, $number:literal) => do
    let out ← cellSlot out
    let number ← literalTerm number
    `(Stmt.op ⟨⟨Instruction.set, ⟨$ty, $number⟩, [], [$out]⟩,
      ⟨(by decide : Ty.Accepts $ty $number), by decide, by decide⟩⟩)


syntax (name := callStmt) "#call " sepBy(cell, ", ") " := " ident (cell)* : term

macro_rules
  | `(#call $[$_:cell],* := $callee:ident $[$_:cell]*) =>
    Lean.Macro.throwErrorAt callee "#call is only allowed inside #fn"


declare_syntax_cat relation

syntax "=" : relation
syntax "<" : relation
syntax ">" : relation
syntax "≤" : relation
syntax "≥" : relation


def relationTerm : Lean.TSyntax `relation → Lean.MacroM (Lean.TSyntax `term)
  | `(relation| =) => `(Relation.eq)
  | `(relation| <) => `(Relation.lt)
  | `(relation| >) => `(Relation.gt)
  | `(relation| ≤) => `(Relation.le)
  | `(relation| ≥) => `(Relation.ge)
  | _              => Lean.Macro.throwUnsupported


open Lean in
def bodyTerm : TSyntax `term → MacroM (TSyntax `term)
  | `([$stmts,*]) => do
    stmts.getElems.foldrM (init := ← `(Body.nil)) fun stmt rest =>
      `(Body.cons $stmt $rest)
  | body => return body


open Lean PrettyPrinter in
@[app_unexpander Body.nil]
def unexpandBodyNil : Unexpander
  | `($(_)) => `([])


open Lean PrettyPrinter in
@[app_unexpander Body.cons]
def unexpandBodyCons : Unexpander
  | `($(_) $stmt [])        => `([$stmt])
  | `($(_) $stmt [$rest,*]) => `([$stmt, $rest,*])
  | _                       => throw ()


syntax "#if " cell relation num " then " term " else " term : term

macro_rules
  | `(#if $cell:cell $relation:relation $number:num then $thenBody else $elseBody) => do
    if number.getNat ≠ 0 then
      Lean.Macro.throwErrorAt number "condition can only compare with 0"
    let slot ← cellSlot cell
    let relation ← relationTerm relation
    let thenBody ← bodyTerm thenBody
    let elseBody ← bodyTerm elseBody
    `(Stmt.ite $slot (by decide) $relation $thenBody $elseBody)


syntax "#loop " term : term

macro_rules
  | `(#loop $body:term) => do
    let body ← bodyTerm body
    `(Stmt.loop $body)


syntax "#break " num : term
syntax "#continue " num : term

macro_rules
  | `(#break $target:num)    => `(Stmt.break ⟨$target, by decide⟩)
  | `(#continue $target:num) => `(Stmt.continue ⟨$target, by decide⟩)


open Lean Elab Term in
partial def resolveCellNames (legend : Array $ Option String) : Syntax → TermElabM Syntax
  | .node info kind args => do
    if kind == ``cellName then
      let name := args[1]!
      let slot ← match legend.findIdx? (· == some name.getId.eraseMacroScopes.toString) with
        | some slot => pure slot
        | none =>
          logErrorAt name m!"unknown cell name {name.getId}"
          pure 0
      let literal := Syntax.mkNumLit (toString slot)
      return (← `(cell| % $literal:num)).raw
    else
      return .node info kind (← args.mapM (resolveCellNames legend))
  | other => return other

open Lean Elab Term in
def readLegendEntry : TSyntax `term → TermElabM (Option String)
  | `($text:str) => return some text.getString
  | `(none)      => return none
  | entry        => throwErrorAt entry "legend entry must be a string or none"

open Lean Elab Term in
partial def resolveCallees (self : Name) : Syntax → StateT (Array Name) TermElabM Syntax
  | stx@(.node info kind args) => do
    match stx with
    | `(#call $[$outs:cell],* := $callee:ident $[$inps:cell]*) => do
      let known ← get
      let known := if known.isEmpty then #[self] else known
      let name ← if callee.getId.eraseMacroScopes.isSuffixOf self
        then pure self
        else realizeGlobalConstNoOverloadWithInfo callee
      let known := if known.contains name then known else known.push name
      set known
      let some number := known.idxOf? name
        | throwErrorAt callee "unknown callee"
      let number := Syntax.mkNumLit (toString number)
      let outs ← outs.mapM fun cell => (liftMacroM (cellSlot cell) : TermElabM Term)
      let inps ← inps.mapM fun cell => (liftMacroM (cellSlot cell) : TermElabM Term)
      return (← `(Stmt.op ⟨⟨Instruction.call, ⟨⟨$number, by decide⟩, ()⟩, [$inps,*], [$outs,*]⟩, by decide⟩)).raw
    | _ => return .node info kind (← args.mapM (resolveCallees self))
  | other => return other

open Lean Meta Elab Term in
def addCallees (frame : Term) (callees : Array Name) : TermElabM Term := do
  let written ← whnf (← elabTermAndSynthesize frame (mkConst ``Frame))
  let_expr Frame.mk args rets auxs manual := written
    | throwErrorAt frame "cannot read the frame"
  unless (← whnf manual).isAppOf ``List.nil do
    throwErrorAt frame "callees are collected from #call, remove them from the frame"
  let args ← exprToSyntax args
  let rets ← exprToSyntax rets
  let auxs ← exprToSyntax auxs
  let others ← (callees.extract 1 callees.size).mapM fun name =>
    `(Frame.signature (Fn.frame $(mkCIdent name)))
  let signatures := #[← `(Signature.fixed $args $rets)] ++ others
  `({ args := $args, rets := $rets, auxs := $auxs, callees := [$signatures,*] })


syntax "#fn " &"frame" " := " term:max &"legend" " := " "#v[" term,* "]" &"body" " := " term:max : term

open Lean Elab Term in
elab_rules : term
  | `(#fn frame := $frame legend := #v[$entries,*] body := $body) => do
    let mut legend : Array (Option String) := #[]
    for entry in entries.getElems do
      let name ← readLegendEntry entry
      if name.isSome && legend.contains name then
        logErrorAt entry m!"duplicate name in legend"
      legend := legend.push name
    let body : TSyntax `term := ⟨← resolveCellNames legend body⟩
    let self? ← getDeclName?
    let (body, callees) ← (resolveCallees (self?.getD .anonymous) body).run #[]
    let body : TSyntax `term := ⟨body⟩
    let frame ← if callees.isEmpty then pure frame else do
      if self?.isNone then
        throwError "#call needs a named function"
      addCallees frame callees
    let body ← liftMacroM (bodyTerm body)
    elabTerm (← `(({ frame := $frame, legend := #v[$entries,*], body := $body } : Fn))) none


syntax "#build_spec " ident ident : term

open Lean Meta Elab Term in
def readSpecVariables (condition : Ident) (kind : Name) : TermElabM (Expr × Array (Name × Expr)) := do
  let type ← inferType (← elabTerm condition none)
  forallTelescope type fun fvars result => do
    unless result.isAppOfArity kind 1 do
      throwErrorAt condition "{condition} must end with {kind} of a function"
    let entries ← fvars.mapM fun fvar => do
      let decl ← fvar.fvarId!.getDecl
      let name := decl.userName
      let type := decl.type
      if type.hasFVar then
        throwErrorAt condition "the type of {name} depends on other variables"
      return (name, type)
    return (result.appArg!, entries)

open Lean Meta Elab Term in
elab_rules : term
  | `(#build_spec $pre $post) => do
    let (function, preVariables) ← readSpecVariables pre ``Fn.Pre
    let (postFunction, postVariables) ← readSpecVariables post ``Fn.Post
    unless ← isDefEq function postFunction do
      throwErrorAt post "{pre} and {post} are about different functions"
    for (name, type) in postVariables do
      let some (_, preType) := preVariables.find? (·.1 == name)
        | throwErrorAt post "{name} is not a variable of {pre}"
      unless ← isDefEq type preType do
        throwErrorAt post "{name} has different types in {pre} and {post}"
    let preNames : Array Term := preVariables.map fun (name, _) => mkIdent name
    let postNames : Array Term := postVariables.map fun (name, _) => mkIdent name
    let types ← preVariables.mapM fun (_, type) => exprToSyntax type
    let witness ← match types.back? with
      | none => `(Unit)
      | some last => types.pop.foldrM (init := last) fun type rest => `($type × $rest)
    let pattern ← match preNames with
      | #[] => `(_)
      | #[name] => pure name
      | _ => `(⟨$preNames,*⟩)
    let function ← exprToSyntax function
    elabTerm (← `(({
      Witness := $witness
      pre := fun _ $pattern => $pre $preNames*
      post := fun _ $pattern => $post $postNames*
    } : Spec (Frame.signature (Fn.frame $function))))) none


open Lean in
def tableTerm (entries : Array Term) : MacroM Term := do
  if entries.isEmpty then
    return ← `(fun index => index.elim0)
  let mut patterns : Array Term := #[]
  for number in [0:entries.size] do
    patterns := patterns.push (← `(⟨$(quote number), _⟩))
  let count : Term := quote entries.size
  patterns := patterns.push (← `(⟨number + $count, hBound⟩))
  let impossible ← `(absurd (show number + $count < $count from hBound) (by omega))
  let entries := entries.push impossible
  `(fun index => match index with $[| $patterns => $entries]*)

def Fn.calleeSpecs (f : Fn)
  (specs : (callee : Fin f.frame.callees.length) → Spec f.frame.callees[callee])
: (callee : Fin f.frame.callees.length) → Spec f.frame.callees[callee] :=
  specs

syntax "#callee_specs " ident : term

open Lean PrettyPrinter in
@[app_unexpander Fn.calleeSpecs]
def unexpandCalleeSpecs : Unexpander
  | `($(_) $function:ident $_) => `(#callee_specs $function)
  | _ => throw ()

open Lean Meta in
partial def readItems (list : Expr) : MetaM (List Expr) := do
  let_expr List.cons _ item rest := (← whnf list) | return []
  return item :: (← readItems rest)

open Lean Meta Elab Term in
def readCalleeNames (function : Ident) (name : Name) : TermElabM (Array Name) := do
  let frame ← mkAppM ``Fn.frame #[mkConst name]
  let callees ← readItems (← mkAppM ``Frame.callees #[frame])
  let mut names : Array Name := #[]
  for callee in callees do
    if names.isEmpty then
      names := names.push name
      continue
    let_expr Frame.signature calleeFrame := callee
      | throwErrorAt function "cannot read callee {names.size} of {name}"
    let_expr Fn.frame calleeFunction := calleeFrame
      | throwErrorAt function "cannot read callee {names.size} of {name}"
    let .const calleeName _ := calleeFunction
      | throwErrorAt function "cannot read callee {names.size} of {name}"
    names := names.push calleeName
  return names

open Lean Meta Elab Term in
def findSpec (place : Ident) (function : Name) : TermElabM Term := do
  let spec := function.appendAfter "_spec"
  unless (← getEnv).contains spec do
    throwErrorAt place "{spec} is not found, it must be the Spec of {function}"
  return mkCIdent spec

open Lean Meta Elab Term in
elab_rules : term
  | `(#callee_specs $function) => do
    let name ← realizeGlobalConstNoOverloadWithInfo function
    let specs ← (← readCalleeNames function name).mapM (findSpec function)
    let table ← liftMacroM (tableTerm specs)
    elabTerm (← `(Fn.calleeSpecs $(mkCIdent name) $table)) none


syntax "#build_program " "[" ident,* "]" : term

open Lean Meta Elab Term in
elab_rules : term
  | `(#build_program [$functions,*]) => do
    let functions := functions.getElems
    let names ← functions.mapM fun function => realizeGlobalConstNoOverloadWithInfo function
    let mut targets : Array Term := #[]
    let mut equalities : Array Term := #[]
    for function in functions, name in names do
      let callees ← readCalleeNames function name
      let numbers ← callees.mapM fun calleeName => do
        let some number := names.idxOf? calleeName
          | throwErrorAt function "{name} calls {calleeName}, which is not in the program"
        `(⟨$(quote number), by decide⟩)
      targets := targets.push (← liftMacroM (tableTerm numbers))
      equalities := equalities.push
        (← liftMacroM (tableTerm (← callees.mapM fun _ => `(rfl))))
    let resolve ← liftMacroM (tableTerm targets)
    let sameSignature ← liftMacroM (tableTerm equalities)
    let entries : Array Term := names.map fun name => mkCIdent name
    elabTerm (← `(({
      functions := [$entries,*]
      resolve := $resolve
      same_signature := $sameSignature
    } : Program))) none


def Program.specs (program : Program)
  (specs : (index : Fin program.functions.length) → Spec program.functions[index].frame.signature)
: (index : Fin program.functions.length) → Spec program.functions[index].frame.signature :=
  specs

syntax "#program_specs " ident : term

open Lean PrettyPrinter in
@[app_unexpander Program.specs]
def unexpandProgramSpecs : Unexpander
  | `($(_) $program:ident $_) => `(#program_specs $program)
  | _ => throw ()

open Lean Meta Elab Term in
elab_rules : term
  | `(#program_specs $program) => do
    let name ← realizeGlobalConstNoOverloadWithInfo program
    let functions ← readItems (← mkAppM ``Program.functions #[mkConst name])
    let specs ← functions.toArray.mapM fun function => do
      let .const functionName _ := function
        | throwErrorAt program "cannot read the functions of {name}"
      findSpec program functionName
    let table ← liftMacroM (tableTerm specs)
    elabTerm (← `(Program.specs $(mkCIdent name) $table)) none


open Lean Meta in
partial def readEntries (list : Expr) : MetaM (List Expr) := do
  let_expr List.cons _ entry rest := (← whnf list) | return []
  let entry ← whnf entry
  let entry ← if entry.isAppOf ``Option.some
    then pure (mkApp entry.appFn! (← whnf entry.appArg!))
    else pure entry
  return entry :: (← readEntries rest)

open Lean Meta Elab Tactic in
elab "compute_inventory" : tactic => withMainContext do
  let triple ← whnfCore (← getMainTarget)
  let some describes := triple.find? (·.isAppOf ``Inventory.Describes)
    | throwError "compute_inventory: no inventory in the goal"
  let inventory := describes.getArg! 1
  let_expr Vector entryType size := (← whnfR (← inferType inventory))
    | throwError "compute_inventory: inventory is not a vector"
  let entries ← readEntries (← mkAppM ``Vector.toList #[inventory])
  let array ← mkArrayLit entryType entries
  let computed ← mkAppOptM ``Vector.mk #[some entryType, some size, some array, some (← mkEqRefl size)]
  let target := triple.replace fun part => if part == inventory then some computed else none
  replaceMainGoal [← (← getMainGoal).change target]

open Lean Meta Elab Tactic in
def deriveRange (fact : LocalDecl) : TacticM Unit := do
  let type ← instantiateMVars fact.type
  let holds ← Term.exprToSyntax fact.toExpr
  if type.isAppOf ``Register.HoldsNat then
    evalTactic (← `(tactic| (
      have hRange := Register.HoldsNat.range $holds
      simp [Width.size] at hRange)))
  else if type.isAppOf ``Register.HoldsInt then
    evalTactic (← `(tactic| (
      have hRange := Register.HoldsInt.range $holds
      simp [Width.size, CWord.minInt, CWord.maxInt] at hRange)))

open Lean Elab Tactic in
elab "derive_ranges" : tactic => withMainContext do
  for fact in ← getLCtx do
    deriveRange fact

open Lean Meta in
def readWitnessNames (spec : Expr) : MetaM (Array Name) := do
  let_expr Spec.mk _ _ pre _ := (← whnf spec)
    | throwError "cannot read {spec}"
  lambdaBoundedTelescope pre 2 fun binders body => do
    match ← matchMatcherApp? body with
    | some matcher =>
      lambdaTelescope matcher.alts[0]! fun variables _ =>
        variables.mapM (·.fvarId!.getUserName)
    | none => (binders.extract 1 2).mapM (·.fvarId!.getUserName)

open Lean Meta Elab Tactic in
elab "step_enter" : tactic => withMainContext do
  match_expr (← whnfR (← getMainTarget)) with
  | Fn.Triple _ _ _ _ =>
    evalTactic (← `(tactic| (
      apply Fn.triple_of_inventory
      intro linkage args st pre)))
  | Fn.Satisfies _ _ _ spec =>
    let names := (← readWitnessNames spec).map mkIdent
    let spec ← Term.exprToSyntax spec
    let introduce ← match names with
      | #[name] => `(tactic| intro $name:ident args st pre)
      | _ => do
        let patterns ← names.mapM fun name => `(rcasesPat| $name:ident)
        `(tactic| rintro ⟨$[$patterns],*⟩ args st pre)
    evalTactic (← `(tactic| (
      refine Fn.satisfies_of_inventory _ _ _ $spec (Spec.pre $spec ()) (fun _ _ _ pre => pre) ?_
      $introduce:tactic)))
  | _ => throwError "step_enter: the goal is neither Fn.Triple nor Fn.Satisfies"
  evalTactic (← `(tactic| (
    repeat obtain ⟨_, pre⟩ : _ ∧ _ := pre
    subst args
    try clear st
    compute_inventory
    derive_ranges)))

macro "step_finalize" : tactic => `(tactic| first
  | (apply Body.triple_nil_inventory
     intro rets st
     and_intros
     all_goals try refine Register.HoldsNat.of_eq (by assumption) ?_
     all_goals try refine Register.HoldsInt.of_eq (by assumption) ?_
     all_goals (try clear st; try clear rets))
  | (apply Body.triple_nil_known
     repeat apply Exists.intro
     refine And.intro rfl ?_
     repeat refine And.intro (by assumption) ?_
     and_intros))

open Lean Elab Tactic in
def factIdents (cellName : Option String) (fallback : String)
: TacticM (Ident × Ident × Ident) := do
  let base := cellName.getD fallback
  let toIdent (text : String) : TacticM Ident := do
    let name := Name.mkSimple text
    if cellName.isSome
      then return mkIdent name
      else return mkIdent (← MonadQuotation.addMacroScope name)
  return (← toIdent base, ← toIdent (base ++ "'"), ← toIdent ("h" ++ base.capitalize))

open Lean Meta in
def readNextStmt (goal : Expr) : MetaM (Name × Array (Option String)) := do
  let_expr Body.Triple _ frame _ _ _ body _ := (← whnfCore goal)
    | throwError "step_next: the goal is not a body triple"
  let_expr Fn.frame function := frame
    | throwError "step_next: no function in the goal"
  let_expr Body.cons _ _ stmt _ := (← whnf body)
    | throwError "step_next: no instructions left, use step_finalize"
  let_expr Stmt.op _ _ op := (← whnf stmt)
    | throwError "step_next: the next statement is not an instruction"
  let some instr := (← whnf (mkApp2 (mkConst ``Op.instr) frame op)).constName?
    | throwError "step_next: cannot read the instruction"
  let names ← reduce (← mkAppM ``Fn.outputNames #[function, op])
  let some (_, entries) := names.listLit?
    | throwError "step_next: cannot read output names"
  return (instr, entries.toArray.map fun
    | .app (.app (.const ``Option.some _) _) (.lit (.strVal text)) => some text
    | _ => none)

open Lean Meta in
def readCellName (frame slot : Expr) : MetaM (Option String) := do
  let_expr Fn.frame function := frame
    | throwError "no function in the goal"
  let legend ← mkAppM ``Fn.legend #[function]
  let name ← whnf (← mkAppM ``Vector.get #[legend, slot])
  match name with
  | .app (.app (.const ``Option.some _) _) (.lit (.strVal text)) => return some text
  | _ => return none

open Lean Meta in
def readCellText (frame slot : Expr) : MetaM MessageData := do
  match ← readCellName frame slot with
  | some name => return m!"%{name}"
  | none =>
    let_expr Fin.mk _ number _ := (← whnf slot)
      | return m!"%{slot}"
    return m!"%{← whnf number}"

structure NextBlock where
  tactic    : String
  frame     : Lean.Expr
  stmt      : Lean.Expr
  inventory : Lean.Expr
  rest      : Lean.Expr


open Lean Meta Elab Tactic in
def readNextBlock (tactic : String) : TacticM NextBlock := do
  let_expr Body.Triple _ frame _ _ pre body _ := (← whnfCore (← getMainTarget))
    | throwError "{tactic}: the goal is not a body triple"
  let_expr Body.cons _ _ stmt rest := (← whnf body)
    | throwError "{tactic}: no instructions left, use step_finalize"
  let some describes := pre.find? (·.isAppOf ``Inventory.Describes)
    | throwError "{tactic}: no inventory in the goal"
  return { tactic, frame, stmt := ← whnf stmt, inventory := describes.getArg! 1, rest }

open Lean Elab Tactic in
def stepSpill
  (cellNames : Array (Option String)) (fallback : String)
  (op holds : Name)
: TacticM Unit := do
  let op := mkCIdent op
  let holds := mkCIdent holds
  let (word, word', hWord) ← factIdents cellNames[0]! fallback
  let (overflow, overflow', hOverflow) ← factIdents cellNames[1]! "overflow"
  evalTactic (← `(tactic| (
    refine Body.triple_binary_inventory _ rfl rfl ($op _) _
      rfl rfl _ _ ?_ ($holds (by assumption) (by assumption)) ?_
    · intros; exact ⟨_, rfl⟩
    rintro _ ⟨$word, $overflow, $word', $overflow', hResults, $hWord, $hOverflow, hRel, hRange,
      hOverflowMin, hOverflowMax⟩
    subst hResults
    simp [Width.size, CWord.minInt, CWord.maxInt] at hRel hRange
    compute_inventory)))

open Lean Elab Tactic in
def stepProduct
  (cellNames : Array (Option String))
  (op holds : Name)
: TacticM Unit := do
  let op := mkCIdent op
  let holds := mkCIdent holds
  let (word, word', hWord) ← factIdents cellNames[0]! "product"
  let (high, high', hHigh) ← factIdents cellNames[1]! "high"
  evalTactic (← `(tactic| (
    refine Body.triple_binary_inventory _ rfl rfl ($op _) _
      rfl rfl _ _ ?_ ($holds (by assumption) (by assumption)) ?_
    · intros; exact ⟨_, rfl⟩
    rintro _ ⟨$word, $high, $word', $high', hResults, $hWord, $hHigh, hRel, hRange, hHighRange⟩
    subst hResults
    simp [Width.size, CWord.minInt, CWord.maxInt] at hRel hRange hHighRange
    compute_inventory)))

open Lean Meta Elab Tactic in
def stepSet (cellName : Option String) : TacticM Unit := do
  let block ← readNextBlock "step_next"
  let_expr Stmt.op _ _ op := block.stmt
    | throwError "step_next: the next statement is not an instruction"
  let_expr Prod.mk _ _ ty number := (← whnf (mkApp2 (mkConst ``Op.params) block.frame op))
    | throwError "step_next: cannot read the constant"
  let_expr Ty.mk _ facet := (← whnf ty)
    | throwError "step_next: cannot read the type of the constant"
  let isSigned := (← whnf facet).isConstOf ``Facet.signed
  let ty ← Term.exprToSyntax ty
  let number ← Term.exprToSyntax number
  let (constant, _, hConstant) ← factIdents cellName "constant"
  if isSigned then
    evalTactic (← `(tactic|
      refine Body.triple_set_inventory _ rfl
        (fun register => Register.HoldsInt register $ty $number)
        (Register.set_holdsInt (by decide) (by decide)) ?_))
  else
    evalTactic (← `(tactic|
      refine Body.triple_set_inventory _ rfl
        (fun register => Register.HoldsNat register $ty (Int.toNat $number))
        (Register.set_holdsNat (by decide) (by decide)) ?_))
  evalTactic (← `(tactic| (
    intro $constant:ident $hConstant:ident
    try simp only [Int.reduceToNat] at $hConstant:ident
    compute_inventory)))

open Lean Elab Tactic in
elab "step_next" : tactic => withMainContext do
  let (instr, cellNames) ← readNextStmt (← getMainTarget)
  match instr with
  | ``Instruction.uadd => stepSpill cellNames "sum" ``Register.uadd ``Register.uadd_holds
  | ``Instruction.iadd => stepSpill cellNames "sum" ``Register.iadd ``Register.iadd_holds
  | ``Instruction.usub => stepSpill cellNames "diff" ``Register.usub ``Register.usub_holds
  | ``Instruction.isub => stepSpill cellNames "diff" ``Register.isub ``Register.isub_holds
  | ``Instruction.ucarry => stepSpill cellNames "sum" ``Register.ucarry ``Register.ucarry_holds
  | ``Instruction.icarry => stepSpill cellNames "sum" ``Register.icarry ``Register.icarry_holds
  | ``Instruction.umul => stepProduct cellNames ``Register.umul ``Register.umul_holds
  | ``Instruction.imul => stepProduct cellNames ``Register.imul ``Register.imul_holds
  | ``Instruction.set => stepSet cellNames[0]!
  | ``Instruction.copy =>
    evalTactic (← `(tactic| (
      refine Body.triple_copy_inventory _ rfl ?_
      compute_inventory)))
  | _ => throwError "step_next: no rule for {instr}"

open Lean Elab Tactic in
def stepJump (jump : String) (rule : Name) : TacticM Unit := do
  let rule := mkCIdent rule
  evalTactic (← `(tactic| refine $rule _ _ _ _ _ ?_))
    <|> throwError "step_{jump}: the next statement is not #{jump}"
  evalTactic (← `(tactic| (
    try dsimp only [Posts.iteration, Fn.posts]
    first
      | (refine Body.triple_nil_known _ ?_
         show Body.Triple _ _ _ _ _)
      | skip)))

open Lean Elab Tactic in
elab "step_break" : tactic => withMainContext do
  stepJump "break" ``Body.triple_break_nil

open Lean Elab Tactic in
elab "step_continue" : tactic => withMainContext do
  stepJump "continue" ``Body.triple_continue_nil

open Lean Meta in
def readCellContent (block : NextBlock) (slot : Expr) : MetaM Expr := do
  let_expr Option.some _ content := (← whnf (← mkAppM ``Vector.get #[block.inventory, slot]))
    | throwError "{block.tactic}: {← readCellText block.frame slot} is unknown"
  return content

open Lean Meta Elab Tactic in
def readCondition (block : NextBlock) : TacticM Lean.Term := do
  let_expr Stmt.ite _ _ slot _ _ _ _ := (← whnf block.stmt)
    | throwError "{block.tactic}: the next statement is not #if"
  let condition ← readCellContent block slot
  let condition ← Term.exprToSyntax condition
  let findNumber (toIntEq : Name) : TacticM Expr := do
    elabTerm (← `($(mkCIdent toIntEq) (reg := $condition) (by assumption))) none
  let hNumber ← findNumber ``Register.HoldsInt.toInt_eq
    <|> findNumber ``Register.HoldsNat.toInt_eq
    <|> throwError "{block.tactic}: no known number in {← readCellText block.frame slot}"
  Term.exprToSyntax hNumber


structure WrittenCell where
  slot      : Nat
  name      : Option String
  mentioned : Bool


open Lean Meta Elab Tactic in
def readWrittenCells (block : NextBlock) (fact : Lean.Term) : TacticM (List WrittenCell) := do
  let mut cells : List WrittenCell := []
  for slot in ← readEntries (← mkAppM ``Stmt.outs #[block.stmt]) do
    let_expr Fin.mk _ number _ := slot
      | throwError "{block.tactic}: cannot read a written cell"
    let .lit (.natVal number) := (← whnf number)
      | throwError "{block.tactic}: cannot read a written cell"
    if cells.any (·.slot == number) then
      continue
    let name ← readCellName block.frame slot
    let (_, factNumber, _) ← factIdents name "cell"
    let mention := fact.raw.find? fun part =>
      part.isIdent && part.getId.getRoot == factNumber.getId
    cells := cells ++ [{ slot := number, name, mentioned := mention.isSome }]
  return cells


open Lean Elab Tactic in
def unknownIdent (cell : WrittenCell) : TacticM Ident := do
  let base := cell.name.getD s!"cell{cell.slot}"
  return mkIdent (← MonadQuotation.addMacroScope (Name.mkSimple base))

open Lean Meta Elab Tactic in
def buildKnown
  (block : NextBlock) (cells : List WrittenCell) (fact : Lean.Term)
: TacticM Lean.Term := do
  let types ← readEntries (← mkAppM ``Frame.vars #[block.frame])
  let current ← readEntries (← mkAppM ``Vector.toList #[block.inventory])
  let mut entries ← current.toArray.mapM fun entry => Term.exprToSyntax entry
  let mut facts := fact
  let mut binders : Array Ident := #[]
  for cell in cells.reverse do
    unless cell.mentioned do
      let content ← unknownIdent cell
      entries := entries.set! cell.slot content
      binders := #[content] ++ binders
      continue
    let (register, number, _) ← factIdents cell.name "cell"
    let_expr Ty.mk width facet := types[cell.slot]!
      | throwError "{block.tactic}: cannot read the type of %{register}"
    let width ← Term.exprToSyntax width
    let holds ← match (← whnf facet).constName? with
      | some ``Facet.unsigned => `(Register.HoldsNat $register (.unsigned $width) $number)
      | some ``Facet.signed => `(Register.HoldsInt $register (.signed $width) $number)
      | _ => throwError "{block.tactic}: %{register} holds no number"
    entries := entries.set! cell.slot (← `(some $register))
    binders := #[register, number] ++ binders
    facts ← `($holds ∧ $facts)
  let frame ← Term.exprToSyntax block.frame
  let body ← `(known = (#v[$entries,*] : Inventory $frame) ∧ $facts)
  let body ← binders.foldrM (init := body) fun binder body => `(∃ $binder:ident, $body)
  `(fun known => $body)

open Lean Elab Tactic in
def knownPatterns (cells : List WrittenCell) : TacticM (Array (TSyntax `rcasesPat)) := do
  let mut binders : Array (TSyntax `rcasesPat) := #[]
  let mut holds : Array (TSyntax `rcasesPat) := #[]
  for cell in cells do
    if cell.mentioned then
      let (register, number, hHolds) ← factIdents cell.name "cell"
      binders := (binders.push (← `(rcasesPat| $register:ident))).push (← `(rcasesPat| $number:ident))
      holds := holds.push (← `(rcasesPat| $hHolds:ident))
    else
      let content ← unknownIdent cell
      binders := binders.push (← `(rcasesPat| $content:ident))
  return binders.push (← `(rcasesPat| hInventory)) ++ holds

open Lean Meta Elab Tactic in
elab "step_if" : tactic => withMainContext do
  let block ← readNextBlock "step_if"
  let hNumber ← readCondition block
  let_expr Body.nil _ _ := (← whnf block.rest)
    | throwError "step_if: there is code after #if, use step_if with"
  evalTactic (← `(tactic| (
    refine Body.triple_ite_inventory _ rfl $hNumber
      (fun hCondition => ?_) (fun hCondition => ?_)
    <;> simp only [Relation.Accepts] at hCondition)))

open Lean Meta Elab Tactic in
elab "step_if" " with " fact:term : tactic => focus <| withMainContext do
  let block ← readNextBlock "step_if"
  let cells ← readWrittenCells block fact
  let known ← buildKnown block cells fact
  let hNumber ← readCondition block
  let patterns := (← knownPatterns cells).push (← `(rcasesPat| hKnown))
  evalTactic (← `(tactic| (
    refine Body.triple_ite_rest_inventory _ $known rfl $hNumber
      (fun hCondition => ?_) (fun hCondition => ?_) ?_
    all_goals try simp only [Relation.Accepts] at hCondition
    rotate_left 2
    rintro _ ⟨$[$patterns],*⟩
    subst hInventory
    compute_inventory
    rotate_right 2)))

open Lean Meta Elab Tactic in
elab "step_loop" " with " fact:term : tactic => focus <| withMainContext do
  let block ← readNextBlock "step_loop"
  let_expr Stmt.loop _ _ _ := block.stmt
    | throwError "step_loop: the next statement is not #loop"
  let cells ← readWrittenCells block fact
  let invariant ← buildKnown block cells fact
  let hInvariant := mkIdent `hInvariant
  let patterns := (← knownPatterns cells).push (← `(rcasesPat| $hInvariant:ident))
  evalTactic (← `(tactic| (
    refine Body.triple_loop_inventory _ $invariant ?_ ?_
    rotate_left
    rintro _ ⟨$[$patterns],*⟩
    subst hInventory
    compute_inventory)))
  withMainContext do
    for cell in cells do
      if cell.mentioned then
        let (_, _, hHolds) ← factIdents cell.name "cell"
        deriveRange (← getLocalDeclFromUserName hHolds.getId)
  evalTactic (← `(tactic| rotate_right))
  evalTactic (← `(tactic| (
    repeat apply Exists.intro
    refine And.intro rfl ?_
    repeat refine And.intro (by assumption) ?_)))
    <|> throwError "step_loop: the invariant mentions a cell that is unknown before the loop"

open Lean Meta in
partial def freshWitness (names : List Name) (type : Expr) : MetaM (Expr × List Expr) := do
  let type ← whnf type
  if type.isConstOf ``PUnit then
    return (mkConst ``Unit.unit, [])
  match names with
  | name :: others@(_ :: _) =>
    let_expr Prod first second := type
      | throwError "step_call: cannot read the witness type {type}"
    let component ← mkFreshExprMVar first (userName := name)
    let (rest, components) ← freshWitness others second
    return (← mkAppM ``Prod.mk #[component, rest], component :: components)
  | _ =>
    let component ← mkFreshExprMVar type (userName := names.headD `witness)
    return (component, [component])

open Lean Meta in
def closeByFacts (goals : List MVarId) (accepts : Expr → Bool) : MetaM (List MVarId) :=
  goals.filterM fun goal => goal.withContext do
    unless accepts (← whnfR (← goal.getType)) do
      return true
    return !(← goal.assumptionCore)

open Lean Meta Elab Tactic in
def introduceOutputs (block : NextBlock) (op : Expr) : TacticM Unit := do
  let slots ← readEntries (mkApp2 (mkConst ``Op.outs) block.frame op)
  let outputs ← slots.toArray.mapM fun slot => do
    factIdents (← readCellName block.frame slot) "result"
  let registers := outputs.map fun (register, _, _) => register
  let equality ← `(outs = (#v[$registers,*] : Vector Register _))
  let known ← registers.foldrM (init := equality) fun register rest =>
    `(∃ $register:ident, $rest)
  let hVector ← `((Vector.ofFn_getElem (xs := outs)).symm)
  let proof ← registers.foldrM (init := hVector) fun _ rest => `(⟨_, $rest⟩)
  evalTactic (← `(tactic| (
    intro outs
    have hOuts : $known := $proof)))
  for register in registers do
    evalTactic (← `(tactic| obtain ⟨$register:ident, hOuts⟩ := hOuts))
  evalTactic (← `(tactic| (
    subst hOuts
    intro st post
    repeat obtain ⟨_, post⟩ : _ ∧ _ := post)))
  for (register, _, hRegister) in outputs do
    evalTactic (← `(tactic| first
      | (rename Register.HoldsNat $register _ _ => $hRegister
         change Register.HoldsNat $register _ _ at $hRegister:ident)
      | (rename Register.HoldsInt $register _ _ => $hRegister
         change Register.HoldsInt $register _ _ at $hRegister:ident)
      | skip))
    withMainContext do
      if let some fact := (← getLCtx).findFromUserName? hRegister.getId then
        deriveRange fact
  evalTactic (← `(tactic| (
    try clear st
    compute_inventory)))

open Lean Meta Elab Tactic in
def readCalleeSpecs : TacticM (Expr × Expr) := do
  for fact in ← getLCtx do
    let_expr Linkage.Satisfies _ _ specs := (← instantiateMVars fact.type)
      | continue
    return (fact.toExpr, specs)
  throwError "step_call: nothing is known about the callees"

open Lean Meta Elab Tactic in
elab "step_call" : tactic => focus <| withMainContext do
  let block ← readNextBlock "step_call"
  let_expr Stmt.op _ _ op := block.stmt
    | throwError "step_call: the next statement is not #call"
  let_expr Sigma.mk _ _ callee _ := (← whnf (mkApp2 (mkConst ``Op.params) block.frame op))
    | throwError "step_call: the next statement is not #call"
  let (hCallees, specs) ← readCalleeSpecs
  let spec := mkApp specs callee
  let spec ← whnfCore ((← unfoldDefinition? spec).getD spec)
  let slots ← readEntries (mkApp2 (mkConst ``Op.inps) block.frame op)
  let inps ← slots.toArray.mapM fun slot => do
    Term.exprToSyntax (← readCellContent block slot)
  let hInps ← liftMacroM (tableTerm (← slots.toArray.mapM fun _ => `(rfl)))
  let names ← readWitnessNames spec
  let (witness, components) ← freshWitness names.toList (← mkAppM ``Spec.Witness #[spec])
  let hCalleesTerm ← Term.exprToSyntax hCallees
  let calleeTerm ← Term.exprToSyntax callee
  let specTerm ← Term.exprToSyntax spec
  let witnessTerm ← Term.exprToSyntax witness
  evalTactic (← `(tactic|
    refine Body.triple_call_inventory _ $specTerm ($hCalleesTerm $calleeTerm) $witnessTerm
      #v[$inps,*] $hInps ?_ ?_))
  let [preGoal, restGoal] ← getUnsolvedGoals
    | throwError "step_call: expected two goals, pre and the rest of the body"
  setGoals [preGoal]
  evalTactic (← `(tactic| (
    intro st
    and_intros
    all_goals try clear st
    all_goals try exact (rfl : (_ : Vector Register _) = _))))
  let goals ← closeByFacts (← getUnsolvedGoals) fun type =>
    type.isAppOf ``Register.HoldsNat || type.isAppOf ``Register.HoldsInt
  for component in components do
    if (← instantiateMVars component).hasExprMVar then
      let name := (← component.mvarId!.getDecl).userName
      throwError "step_call: cannot find {name} of {spec} among the facts"
  let goals ← closeByFacts goals fun _ => true
  setGoals [restGoal]
  introduceOutputs block op
  setGoals (goals ++ (← getUnsolvedGoals))

open Lean Meta Elab Tactic in
elab "link_program" : tactic => withMainContext do
  let_expr Program.Satisfies _ program _ := (← whnfR (← getMainTarget))
    | throwError "link_program: the goal is not Program.Satisfies"
  let functions ← readItems (← mkAppM ``Program.functions #[program])
  let proofs ← functions.toArray.mapM fun function => do
    let .const name _ := function
      | throwError "link_program: cannot read the functions of {program}"
    let proof := name.appendAfter "_satisfies"
    unless (← getEnv).contains proof do
      throwError "link_program: {proof} is not found, it must prove {name}"
    let callees ← readCalleeNames (mkIdent name) name
    if callees.isEmpty then
      `(fun linkage _ => $(mkCIdent proof) _ linkage)
    else
      let count : Lean.Term := quote callees.size
      let assumptions ← (Array.range callees.size).mapM fun number =>
        `(hLinkage ⟨$(quote number),
          (of_decide_eq_true rfl : ($(quote number) : Nat) < $count)⟩)
      let hCallees ← liftMacroM (tableTerm assumptions)
      `(fun linkage hLinkage => $(mkCIdent proof) _ linkage $hCallees)
  let table ← liftMacroM (tableTerm proofs)
  evalTactic (← `(tactic| exact Program.satisfies _ _ _ $table))

end Monda
