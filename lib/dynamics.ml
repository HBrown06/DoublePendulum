open Lacaml.D

let mass_matrix (params : Parameters.t) (state : State.t) =
    let n = Array.length state.theta in
    let m = Lacaml.D.Mat.create (n + 1) (n + 1) in

    m.{1, 1} <- params.cart_mass +. params.tail_masses.(0);

    for i = 0 to n - 1 do
        let coupling =
            params.lengths.(i)
            *. params.tail_masses.(i)
            *. cos state.theta.(i)
        in

        m.{1, i + 2} <- coupling;
        m.{i + 2, 1} <- coupling
    done;

    for mu = 0 to n - 1 do
        for i = 0 to n - 1 do
        m.{mu + 2, i + 2} <-
            params.lengths.(mu)
            *. params.lengths.(i)
            *. cos (state.theta.(i) -. state.theta.(mu))
            *. params.tail_masses.(max mu i)
        done
    done;

    m

let rhs (params : Parameters.t)(state : State.t) ~(force : float) = 
    let n = Array.length state.theta in
    let b = Lacaml.D.Mat.create (n + 1) 1 in

    let cart_term = ref 0.0 in

    for i = 0 to n - 1 do
        cart_term :=
            !cart_term
            +. params.tail_masses.(i)
            *. params.lengths.(i)
            *. sin state.theta.(i)
            *. state.omega.(i)
            *. state.omega.(i)
    done;

    b.{1, 1} <- !cart_term +. force;

    for mu = 0 to n - 1 do 
        let l_mu = params.lengths.(mu) in
        let theta_mu = state.theta.(mu) in

        let velocity_term = ref 0.0 in

        for i = 0 to n - 1 do
            let l_i = params.lengths.(i) in
            let mass_sum = params.tail_masses.(max i mu) in
            let delta = state.theta.(i) -. state.theta.(mu) in
            let omega_i = state.omega.(i) in

            velocity_term := !velocity_term +. l_mu *. l_i *. sin delta *. mass_sum *. omega_i *. omega_i
        done;

        let gravity_term = params.g *. l_mu *. sin theta_mu *. params.tail_masses.(mu) in

        b.{mu + 2, 1} <- !velocity_term -. gravity_term
        
    done;

    b

(**
    Given the parameters defining the system and the current state, find the angular acceleration of each pendulum.

    @param params a Parameter record of type t;
    @param state a State record of type t.

    Returns an array of the alpha values.
*)
let accelerations (params : Parameters.t)(state : State.t) ~(force : float)= 
    let m = mass_matrix params state in
    let b = rhs params state ~force in
    let n = Array.length state.theta in

    Lacaml.D.posv m b;

    let a = b.{1, 1} in

    let alpha = Array.init n (fun i ->b.{i + 2, 1}) in

    (a, alpha)

let derivative ?(force = 0.0) (params : Parameters.t) (state : State.t): Derivative.t = 
    let a, alpha = accelerations params state ~force in
    {
        v = state.v;
        a = a;
        omega = Array.copy state.omega;
        alpha = alpha;
    }