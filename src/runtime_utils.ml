open Hardcaml

let create_scope_from_shared_config ~flatten_design (config : Lws.Config.t) =
  let%tydi { auto_label_hierarchical_ports; timeout = _; assertions } = config in
  Scope.create
    ~flatten_design
    ~auto_label_hierarchical_ports
    ~trace_properties:
      (if assertions
       then Scope.Trace_properties.create ~enable_assertions:true ()
       else Scope.Trace_properties.none)
    ()
;;
