open IStd

module F = Format
module L = Logging

module CallbackSet = AbstractDomain.FiniteSet(Procname)
module TopCallbackSet = AbstractDomain.TopLifted(AbstractDomain.FiniteSet(Procname))

module TF = struct 
  module CFG = ProcCfg.Normal
  module Domain = TopCallbackSet
  type analysis_data = IntraproceduralAnalysis.t

  let does_call_func name (c : Absint.HilInstr.call)= 
    match c with
  | Direct pname -> String.is_substring ~substring:name (Procname.get_method pname)
  | Indirect _ -> false

  let is_register_callback = does_call_func "register_callback"
  (*let is_sandbox_invoke = does_call_func "sandbox_invoke"*)

  let add_cb_to_state (astate : Domain.t) (cb : Procname.t) = TopCallbackSet.map (CallbackSet.add cb) astate
  let parse_and_add_to_state (astate : Domain.t) (cb : HilExp.t) = 
    match cb with
    | Constant c ->
      (match c with
        | Cfun p -> add_cb_to_state astate p
        (*TODO: this should really raise an exception*)
        | _ -> L.die InternalError 
        "Constant argument to register_callback is of unexpected type %s" (F.asprintf "%a" (IR.Const.pp Pp.text) c)
      )
    | Closure (p, _) -> add_cb_to_state astate p
    (*TODO: this should also raise an exception*)
    | _ -> 
      L.die InternalError "Callback argument to register_callback is not closure or constant, instead %a" HilExp.pp cb

  let exec_instr (astate : Domain.t) (_ : analysis_data) (_ : CFG.Node.t) (_ : int) (instr : HilInstr.t) = 
    match instr with
    | Call (_, c, args, _, _) ->
      if is_register_callback c then
        let cb = List.hd_exn args in
        parse_and_add_to_state astate cb
      else 
        astate
    | _ -> astate


  let pp_session_name _ _ = ()
end

module AutosanAnalyzer = LowerHil.MakeAbstractInterpreter(TF)

let checker analysis_data = 
  let _ = AutosanAnalyzer.compute_post analysis_data ~initial:(NonTop CallbackSet.empty) analysis_data.IntraproceduralAnalysis.proc_desc in
  ()