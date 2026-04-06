open Core
open Hardcaml

module Simulator_specific = struct
  module Cyclesim = struct
    module Waveform = Hardcaml_waveterm.Waveform

    type ('i, 'o) t =
      { simulator : ('i, 'o) Cyclesim.t
      ; waveform : Waveform.t option
      }
  end

  module Evsim = struct
    module Evsim = Hardcaml_event_driven_sim.Two_state_simulator
    module Waveform = Evsim.Waveterm.Waveform

    type t =
      { simulator : Evsim.Simulator.t
      ; waveform : Waveform.t option
      }
  end

  type ('i, 'o) t =
    | Cyclesim of ('i, 'o) Cyclesim.t
    | Evsim of Evsim.t
end

type ('i, 'o) internal =
  { simulator_specific : ('i, 'o) Simulator_specific.t
  ; trigger_by_clock_port_name : Lws_trigger.t String.Map.t
  }

type ('i, 'o) t =
  { inputs : 'i
  ; outputs : 'o Before_and_after_edge.t
  ; internal : ('i, 'o) internal
  (** Access the underlying simulator object. Users should be careful interacting with the
      underlying simulator, as that can mess with how LWS interacts with the simulators. *)
  }

let simulator_specific t = t.internal.simulator_specific

let resolve_trigger_by_clock_port_name t p =
  Map.find t.internal.trigger_by_clock_port_name p
;;

let spawn_in_clock_domain
  ~(here : [%call_pos])
  (handle : Lws.Handler.t @ local)
  (sim_ports : _ t)
  ~clock_domain
  thunk
  =
  let trigger =
    match clock_domain with
    | `Port_name port_name ->
      (match resolve_trigger_by_clock_port_name sim_ports port_name with
       | None ->
         raise_s
           [%message "No clock port matching the given port name" ~_:(port_name : string)]
       | Some x -> x)
  in
  Lws.spawn ~trigger ~here handle thunk
;;

module M (I : T1) (O : T1) = struct
  type nonrec t = (Bits.t ref I.t, Bits.t ref O.t) t
end

module Private = struct
  let create ~inputs ~outputs ~simulator_specific ~trigger_by_clock_port_name =
    { inputs; outputs; internal = { simulator_specific; trigger_by_clock_port_name } }
  ;;
end

module Waveform = struct
  type 'a with_options =
    ?display_rules:Hardcaml_waveterm.Display_rules.t
    -> ?display_width:int
    -> ?display_height:int
    -> ?display_values:bool
    -> ?wave_width:int
    -> ?signals_width:int
    -> ?start_cycle:int
    -> ?signals_alignment:Hardcaml_waveterm.Text_alignment.t
    -> 'a

  let print'
    cyclesim
    evsim
    ()
    ?display_rules
    ?display_width
    ?display_height
    ?display_values
    ?wave_width
    ?signals_width
    ?start_cycle
    ?signals_alignment
    t
    =
    match simulator_specific t with
    | Cyclesim { waveform; _ } ->
      Option.iter waveform ~f:(fun waves ->
        cyclesim
          ?display_rules
          ?display_width
          ?display_height
          ?display_values
          ?wave_width
          ?signals_width
          ?start_cycle
          ?signals_alignment
          waves)
    | Evsim { waveform; _ } ->
      Option.iter waveform ~f:(fun waves ->
        evsim
          ?display_rules
          ?display_width
          ?display_height
          ?display_values
          ?wave_width
          ?signals_width
          ?start_cycle
          ?signals_alignment
          waves)
  ;;

  let print ?channel =
    print'
      (Simulator_specific.Cyclesim.Waveform.print ?channel)
      (Simulator_specific.Evsim.Waveform.print ?channel)
      ()
  ;;

  let expect ?show_digest ?serialize_to =
    print'
      (Simulator_specific.Cyclesim.Waveform.expect ?show_digest ?serialize_to)
      (Simulator_specific.Evsim.Waveform.expect ?show_digest ?serialize_to)
      ()
  ;;

  let expect_exact ?show_digest ?serialize_to =
    print'
      (Simulator_specific.Cyclesim.Waveform.expect_exact ?show_digest ?serialize_to)
      (Simulator_specific.Evsim.Waveform.expect_exact ?show_digest ?serialize_to)
      ()
  ;;
end
