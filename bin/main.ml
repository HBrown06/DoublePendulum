open Double_Pendulum

(* System Parameters *)

let n =
    if Array.length Sys.argv > 1 then
        int_of_string Sys.argv.(1)
    else
        2

let cart_mass = 2.0
let masses = Array.make n 1.0
let lengths = Array.make n 1.0
let g = 9.81
let h = 0.001

let params = Parameters.create cart_mass masses lengths g

(* Initial Conditions *)

let make_initial_state offset : State.t =
    {
        x = 0.0;
        v = 0.0;
        theta = Array.init n (fun i ->
            if i = 0 then Float.pi /. 2.0 +. offset
            else 0.0
        );
        omega = Array.make n 0.0;
    }

let initial_states = [
    make_initial_state 0.0;
    make_initial_state 0.01;
    make_initial_state 0.02;
]

(* Mechanical Energy *)

let energy (params : Parameters.t) (state : State.t) =
    let n = Array.length state.theta in

    let kinetic = ref (
        0.5
        *. (params.cart_mass +. params.tail_masses.(0))
        *. state.v *. state.v
    ) in

    for i = 0 to n - 1 do
        kinetic :=
            !kinetic
            +. params.tail_masses.(i)
            *. params.lengths.(i)
            *. state.v
            *. state.omega.(i)
            *. cos state.theta.(i)
    done;

    for i = 0 to n - 1 do
        for j = 0 to n - 1 do
            kinetic :=
                !kinetic
                +. 0.5
                *. params.lengths.(i)
                *. params.lengths.(j)
                *. state.omega.(i)
                *. state.omega.(j)
                *. cos (state.theta.(i) -. state.theta.(j))
                *. params.tail_masses.(max i j)
        done
    done;

    let potential = ref 0.0 in

    for i = 0 to n - 1 do
        potential :=
            !potential
            +. params.g
            *. params.lengths.(i)
            *. (1.0 -. cos state.theta.(i))
            *. params.tail_masses.(i)
    done;

    !kinetic +. !potential

(* Simulation Interface *)

let step (state : State.t) ?(force = 0.0) dt =
    Integrator.runge_kutta_4
        state
        (Dynamics.derivative ~force params)
        dt

let rec advance (state : State.t) force steps =
    if steps <= 0 then
        state
    else
        let next_state = step state ~force h in
        advance next_state force (steps - 1)

(* CSV Generation *)

let write_header oc n =
    Printf.fprintf oc "run,time,x,v";

    for i = 1 to n do
        Printf.fprintf oc ",theta%d" i
    done;

    for i = 1 to n do
        Printf.fprintf oc ",omega%d" i
    done;

    Printf.fprintf oc ",energy\n"

let write_state
    (run_id : int)
    (state : State.t)
    (time : float)
    (out : out_channel) =

    Printf.fprintf out "%d,%.10f,%.10f,%.10f"
        run_id time state.x state.v;

    Array.iter
        (fun theta -> Printf.fprintf out ",%.10f" theta)
        state.theta;

    Array.iter
        (fun omega -> Printf.fprintf out ",%.10f" omega)
        state.omega;

    Printf.fprintf out ",%.15g\n" (energy params state)

let rec simulate run_id state time final_time time_step force out =
    if time >= final_time then
        ()
    else begin
        write_state run_id state time out;

        let next_state = step state ~force time_step in

        simulate
            run_id
            next_state
            (time +. time_step)
            final_time
            time_step
            force
            out
    end

let run_csv () =
    let out = open_out "data/simulation.csv" in

    write_header out n;

    List.iteri
        (fun i state ->
            simulate i state 0.0 40.0 h 0.0 out
        )
        initial_states;

    close_out out

(* Python Communication Interface *)

let print_state (state : State.t) =
    Printf.printf "%.17g,%.17g" state.x state.v;

    Array.iter
        (fun theta -> Printf.printf ",%.17g" theta)
        state.theta;

    Array.iter
        (fun omega -> Printf.printf ",%.17g" omega)
        state.omega;

    Printf.printf "\n%!"

let rec serve (state : State.t) =
    match read_line () with
    | exception End_of_file -> ()

    | line ->
        match String.split_on_char ' ' (String.trim line) with

        | ["STEP"; force_string; steps_string] ->
            let result =
                match
                    float_of_string_opt force_string,
                    int_of_string_opt steps_string
                with
                | Some force, Some steps
                    when Float.is_finite force && steps > 0 ->
                    Some (advance state force steps)
                | _ -> None
            in

            begin match result with
            | Some next_state ->
                print_state next_state;
                serve next_state

            | None ->
                Printf.printf "ERROR\n%!";
                serve state
            end

        | ["RESET"] ->
            let initial_state = make_initial_state 0.0 in
            print_state initial_state;
            serve initial_state

        | ["STATE"] ->
            print_state state;
            serve state

        | ["ENERGY"] ->
            Printf.printf "%.17g\n%!" (energy params state);
            serve state

        | ["QUIT"] ->
            ()

        | _ ->
            Printf.printf "ERROR\n%!";
            serve state

(* Entry Point *)

let () =
    if Array.length Sys.argv > 2
        && Sys.argv.(2) = "--server"
    then
        serve (make_initial_state 0.0)
    else
        run_csv ()