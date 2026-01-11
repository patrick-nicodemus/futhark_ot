open Bigarray
include Futharkcore
module T = Domainslib.Task

type f64_genarray = (float, float64_elt, c_layout) Genarray.t

let default_params : params = 
  { 
    rho1 = 4000.;
    rho2 = 4000.;
    epsilon = 100.;
    safe_for_exp = 100.;
    exp_absorb_cutoff = 1e100;
    tol_sinkhorn = 1e-6;
    tol_outerloop = 1e-7; 
  } ;;

let npy_open : string -> f64_genarray = fun file -> 
  Npy.read_copy file |> Npy.to_bigarray c_layout float64 |> Option.get;;

let k_of_i ~n ~i =
  n * i - (i * (i+1))/2

let vectorform_coords ~n ~i ~j = 
  assert (j > i);
  (k_of_i ~n ~i) + j - i - 1

let read_dir (readfile : string -> 'a) (dir : string) =
  let filenames = Sys.readdir dir in
  let pipeline a = a |> Filename.concat dir |> readfile in
  Base.Sequence.map ~f:pipeline (Base.Array.to_sequence filenames)

let read_dir_i (readfile : int -> string -> 'a) (dir : string) (n : int option)=
  let filenames =
    match n with
    | None -> Sys.readdir dir
    | Some k -> Array.sub (Sys.readdir dir) 0 k
  in
  let pipeline i a = a |> Filename.concat dir |> readfile i in
  Base.Sequence.mapi ~f:pipeline (Base.Array.to_sequence filenames)

(* Does not do error checking for dimension. Raises an exception if it can't be read. *)
let bigarray_of_npy filename =
  Npy.read_mmap filename ~shared:false
  |> Npy.to_bigarray c_layout Float64
  |> function
    | None -> raise (Invalid_argument "Help")
    | Some bigarray -> bigarray

let copy_to index filename bigarray () =
  Genarray.blit
  (bigarray_of_npy filename)
  (Genarray.slice_left bigarray [| index |] )

let create_gen_2d x y =
  Genarray.create Float64 c_layout [| x ; y |]

let read_npy_pt_clouds dirname (n : int option) =
  let file_names =
    let a = Sys.readdir dirname in
    match n with
    | None -> a
    | Some k -> Array.sub a 0 k
  in
  let first_file = (Filename.concat dirname (file_names.(0))) in
  let bigarray0 = (bigarray_of_npy first_file) in
  let num_pts = Genarray.nth_dim bigarray0 0 in
  let spatial_dim = Genarray.nth_dim bigarray0 1 in
  let pt_cloud_array =
    Genarray.create Float64 c_layout [| Array.length file_names ; num_pts; spatial_dim |]
  in
  read_dir_i (fun i a -> copy_to i a pt_cloud_array ()) dirname n |>
    (fun s -> Base.Sequence.iter s ~f:(fun () -> ()));
  pt_cloud_array

let pairwise_iter n (f : int -> int -> int -> _ ) =
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let k = vectorform_coords ~n ~i ~j in
      f i j k
    done
  done

let write_to_file output_filename num_pt_clouds file_names arr =
  let out_channel = open_out output_filename in
  let () = Printf.fprintf out_channel "file1,file2,GW_cost,KL1,KL2,QKL,total_cost\n" in
  let open Genarray in
  let f i j k =
    Printf.fprintf out_channel "%s,%s,%f,%f,%f,%f,%f\n"
      file_names.(i)
      file_names.(j)
      (get arr [| k; 0 |])
      (get arr [| k; 1 |])
      (get arr [| k; 2 |])
      (get arr [| k; 3 |])
      (get arr [| k; 4 |])
  in
  pairwise_iter num_pt_clouds f;
  close_out out_channel  


let test_file_write filename = 
  let oc = open_out filename in
  (* create or truncate file, return channel *)
  (Printf.fprintf oc "%s\n" "Hello, world";
   (* write something *)
  close_out oc; 
  Sys.remove filename);;

(** point_clouds is of shape (m, n, k), where m is the number of point clouds, n is the number of points per cloud, and k is the dimension of Euclidean space. *)
module type Space = sig
  type t
  type arr
  val slice_left: arr -> int -> t
  val num_pts_arr: arr -> int
  val num_spaces: arr -> int
  val unbalanced_gw_f64: Context.t ->
    t -> Array_f64_1d.t ->
    t -> Array_f64_1d.t ->
    params ->
    (float, float64_elt, c_layout) Genarray.t    
  val unbalanced_gw_pairwise_f64: Context.t -> arr -> params ->
    (float, float64_elt, c_layout) Genarray.t
end

module TwoPass(S: Space) = struct
  include S
  let unbalanced_gw_f64_increasing_eps ctx (x  : S.t) mu (y : S.t) nu (params: params) =
  let rec unbalanced_gw_f64_helper ctx (params: params) x mu y nu =
    let result = S.unbalanced_gw_f64 ctx x mu y nu params in
    let () = Context.sync ctx in
    if Float.is_nan (Genarray.get result [| 4 |]) ||
         (Genarray.get result [| 4 |]) <= 0.0
    then unbalanced_gw_f64_helper ctx
        {params with epsilon = params.epsilon *. 1.04} x mu y nu
    else
      result
  in
  unbalanced_gw_f64_helper ctx params x mu y nu;;

  let unbalanced_gw_f64_two_pass (params: params) ?(verbose=true)
      (output_file_name_nans: string)
      (output_file_name_complete: string)
      (point_clouds  : S.arr)
    =
    let () = test_file_write output_file_name_nans in
    let () = test_file_write output_file_name_complete in
    let count_pts = S.num_pts_arr point_clouds in
    let count_spaces = S.num_spaces point_clouds in
    let ctx = Context.v ~auto_sync:true () in
    (if verbose then print_endline "Starting parallel UGW computation...");
    let time0 = Unix.gettimeofday () in
    let output = (S.unbalanced_gw_pairwise_f64 ctx point_clouds params) in
    let time1 = Unix.gettimeofday () in
    (if verbose then Printf.printf 
         "Finished bulk parallel UGW computation in %f, Starting pairwise UGW on entries with nan." 
         (time1 -. time0); flush stdout);
    Npy.write output output_file_name_nans;
    let u = uniform count_pts |> Array_f64_1d.v ctx in
    let k = ref 0 in
    let open Genarray in
    for i=0 to count_spaces - 1 do
      (if verbose && !k mod 100 = 0 then Printf.printf "%d\n" !k);
      let open S in 
      let pt_cloud_i = slice_left point_clouds i in
      for j = i + 1 to count_spaces - 1 do
        (if let x = (get output [| !k; 4 |]) in Float.is_nan x || x = 0. then
           let pt_cloud_j = slice_left point_clouds j in
           blit
             (unbalanced_gw_f64_increasing_eps ctx pt_cloud_i u pt_cloud_j u params)
             (Genarray.slice_left output [| !k |]));
        assert (!k < (dims output).(0));
        k := !k+1
      done
    done;
    Npy.write output output_file_name_complete;;
end

module Squareform = struct
  include Squareform
  include TwoPass(Squareform)
end
module Pt_cloud = struct
  include Pt_cloud
  include TwoPass(Pt_cloud)
end

let unbalanced_gw_f64_two_pass_squareform = Squareform.unbalanced_gw_f64_two_pass;;
let unbalanced_gw_f64_two_pass_pt_cloud = Pt_cloud.unbalanced_gw_f64_two_pass;;

let unbalanced_gw_f64_ptclouds ctx filename1 filename2 (params : params) =
  
  let x1 = (Pt_cloud.t_of_npy filename1)  in
  let u = uniform (Pt_cloud.num_pts_t x1) |> Array_f64_1d.v ctx in
  let x2 = (Pt_cloud.t_of_npy filename2) in
  let v = uniform (Pt_cloud.num_pts_t x2) |> Array_f64_1d.v ctx in
  Pt_cloud.unbalanced_gw_f64 ctx x1 u x2 v params;;

let pairs n =
  let m = ((n * (n-1))/2) in
  let ijs = Array.make m (0,0) in
  let k = ref 0 in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let () = ijs.(!k) <- (i,j) in
      k := !k + 1
    done
  done;
  ijs

let pairwise_parallel (op : 'a -> 'a -> float) (arr : 'a array) num_domains =
  let n = (Array.length arr) in
  let ijs = pairs n in
  let output_array = Array1.create (float64) c_layout (Array.length ijs) in
  let pool = T.setup_pool ~num_domains () in
  let parallel_fn k =
    let i, j = ijs.(k) in
    let x, y = arr.(i), arr.(j) in
    Array1.set output_array k (op x y)
    (* let u1 = uniform (Squareform.num_pts_t icdm1) |> Array_f64_1d.v ctx in
    let u2 = uniform (Squareform.num_pts_t icdm2) |> Array_f64_1d.v ctx in *)
    (* let temp_array = Squareform.unbalanced_gw_f64 ctx icdm1 u1 icdm2 u2 params in *)
    (* Context.sync ctx; *)
    (* Genarray.(blit temp_array (slice_left output_array [| k |])) *)
  in
  T.parallel_for pool ~start:0 ~finish:((Array.length arr)-1) ~body:parallel_fn;
  output_array

let pairwise_parallel_to_file (op : 'a -> 'a -> float) (arr : 'a array) num_domains 
  (outfile: string)
  =
  test_file_write outfile;
  let arr = pairwise_parallel op arr num_domains in
  Npy.write1 arr outfile
;;

let unbalanced_gw_pairwise_variable_size num_threads ctx_array ~rho1 ~rho2 ~eps
    (distance_matrices : Squareform.t array) =
  let params : params = { rho1; rho2; epsilon = eps; exp_absorb_cutoff=1e30;
                 safe_for_exp=30.; tol_sinkhorn=0.001; tol_outerloop=0.000001 } in
  let ijs = pairs (Array.length distance_matrices) in
  let m = Array.length ijs in
  let output_array = Genarray.create Float64 c_layout [| m; 5 |] in
  let pool = T.setup_pool ~num_domains:num_threads () in
  let gw_index k =
    let i, j = ijs.(k) in
    let ctx = ctx_array.(k) in
    let icdm1, icdm2 = distance_matrices.(i),distance_matrices.(j) in
    let u1 = uniform (Squareform.num_pts_t icdm1) |> Array_f64_1d.v ctx in
    let u2 = uniform (Squareform.num_pts_t icdm2) |> Array_f64_1d.v ctx in
    let temp_array = Squareform.unbalanced_gw_f64 ctx icdm1 u1 icdm2 u2 params in
    Context.sync ctx;
    Genarray.(blit temp_array (slice_left output_array [| k |]))
  in
  T.parallel_for pool ~start:0 ~finish:(m-1) ~body:gw_index;
  output_array

 let time_and_output ~msg:string fn =
    print_endline string;
    let time0 = Unix.gettimeofday () in
    let output = fn () in
    let time1 = Unix.gettimeofday () in
    Printf.printf "Time: %f\n" (time1 -. time0); flush stdout;
    output
  