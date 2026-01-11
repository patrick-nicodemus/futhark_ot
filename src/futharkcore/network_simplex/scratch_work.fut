import "../tree2"

module type network_simplex_context = {
  module tree : tree
  include WeightedDiGraph with node = tree.index
  val num_bits : i32
  val get_bit :i32 -> N.t -> i32
  type direction = #up | #down
  val parent_arc : node -> (arc , direction)
  type node_potentials[k] = tree.data [k] N.t
}

module network_simplex(M : network_simplex_context) = {
  module N = M.N -- Numeric foundation
  type index = M.tree.index
  type t = N.t

  import "lib/github.com/diku-dk/sorts/radix_sort"
  import "lib/github.com/diku-dk/segmented/segmented"

  def xor (x: bool) (y: bool) = bool.(x != y)
  def begin_streak [n] (b: [n]bool) : [n]i64 =
    let diffs =
      ([false] ++ map2 xor (map (\i -> b[i]) (0..<(n-1))) (map (\i -> b[i+1])
							       (0..<(n-1)))) :> [n]bool
    in
    let a = map (\i -> if diffs[i] then i else 0) (iota n) in
    segmented_scan (i64.+) (0) diffs a

  def initial_spanning_tree_ot [n][m] (mu: [n]N.t) (nu: [m]N.t) :
   M.tree.structure[(n+m)] =
    let f (i: i64) =
      let mu_cum = scan (N.+) (N.i32 0) mu in
      let nu_cum = scan (N.+) (N.i32 0) nu in
      if i == 0 then (N.i32 0) else
      if i == n then (N.i32 0) else
      if i < n then mu_cum[i-1] else
	nu_cum[(i-n)-1]
    in
    let Y = 
      let X = radix_sort_by_key f (M.num_bits) (M.get_bit) (0..<(n+m)) in
      begin_streak (map (\i -> i < n) X) |> map (\i -> i64.max 0 (i-1))
    in
    M.tree.construct Y 0
    
  -- Given a tree on a graph, we can compute the node potentials.
  def compute_node_potentials [n] (ts : M.tree.structure[n]) =
    let parents = M.tree.of M.parent_arc ts in
    let cost = M.tree.map
	       (\(arc, orientation) ->
		  (match orientation
		   case #up -> N.neg (M.cost arc)
		   case #down -> M.cost arc)) parents in
    M.tree.top_down_scan (N.+) ts cost

  def compute_flows [n] (ts: M.tree.structure[n]) (node_potentials: M.tree.data[n] N.t) =
    M.tree.bottom_up_scan (N.+) (N.i32 0) ts node_potentials

  -- n : number of nodes
  type algorithm_state [n] = {
      supply : [n]M.N.t
  }
}
