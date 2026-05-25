open IStd

module F = Format
module L = Logging

module CallbackSet = AbstractDomain.FiniteSet(Procname)
module TopCallbackSet = AbstractDomain.TopLifted(AbstractDomain.FiniteSet(Procname))

type domain = TopCallbackSet.t

let sbx_invoke_info = IssueType.register_dynamic
  ~id:"SANDBOX_INVOKE_REWRITE"
  ~hum:"Possible callbacks at location"
  Info
  Checker.AutoSan

module TF = struct
  module CFG = ProcCfg.Normal
  module Domain = TopCallbackSet
  type analysis_data = domain InterproceduralAnalysis.t

  let does_call_func (pred : Procname.t -> bool) (c : Absint.HilInstr.call)= 
    match c with
  | Direct pname -> pred pname
  | Indirect _ -> false

  let is_register_callback = does_call_func (
    fun pname -> 
    String.is_substring ~substring:"register_callback" (Procname.get_method pname) && not (String.is_substring ~substring:"unregister_callback"
    (Procname.get_method pname))
  )
  let is_sandbox_invoke = does_call_func 
  (fun pname -> String.is_substring ~substring:"invoke_with_func_ptr" (Procname.get_method pname))

  let add_cb_to_state (astate : Domain.t) (cb : Procname.t) = 
    L.progress "Adding thing to astate";
    TopCallbackSet.map (CallbackSet.add cb) astate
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
    | _ -> astate
      (*
      * TODO: there are some weird things that cause this place to be hit
      L.die InternalError "Callback argument to register_callback is not closure or constant, instead %a"  HilExp.pp cb
      *)

  let exec_instr (astate : Domain.t) ({InterproceduralAnalysis.proc_desc; err_log} as analysis_data) 
    (_ : CFG.Node.t) (_ : int) (instr : HilInstr.t) =
    match instr with
    | Call (_, c, args, _, loc) ->
      if is_register_callback c then begin
        L.progress "register_callback args: [%a]@."
          (PrettyPrintable.pp_collection ~pp_item:HilExp.pp) args ;
        let cb = (match List.nth args 1 with
        | Some c -> c
        | None -> L.die InternalError "Expected more than one argument to register_callback"
        )
        in
        parse_and_add_to_state astate cb
      end
      else if is_sandbox_invoke c then begin
        L.progress "Is sandbox invoke";
        Reporting.log_issue proc_desc err_log ~loc ~ltr:[] Checker.AutoSan sbx_invoke_info
        (F.asprintf "Thingy: %a" TopCallbackSet.pp astate);
        astate
      end else 
      (
        match c with
        | Direct callee_pname -> (
          match analysis_data.InterproceduralAnalysis.analyze_dependency callee_pname with
          | Ok callee_summary -> Domain.join astate callee_summary
          | Error _ -> astate )
        | Indirect _ -> astate )
    | _ -> astate


  let pp_session_name _ _ = ()
end

module AutosanAnalyzer = LowerHil.MakeAbstractInterpreter(TF)

let pp_domain = TopCallbackSet.pp

let checker analysis_data =
  let post = AutosanAnalyzer.compute_post analysis_data ~initial:(NonTop CallbackSet.empty) analysis_data.InterproceduralAnalysis.proc_desc in
  Option.iter post ~f:(fun p ->
    Logging.progress "Computed post %a for %a \n"
      TopCallbackSet.pp p Procname.pp (Procdesc.get_proc_name analysis_data.InterproceduralAnalysis.proc_desc)) ;
  post