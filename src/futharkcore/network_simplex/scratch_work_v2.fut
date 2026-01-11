import "tree2"

module type network_simplex_context = {
  module N : numeric
  val num_bits : i32
  val get_bit : i32 -> N.t -> i32
  type direction = #up | #down
  type node_potentials[k] = tree.data [k] N.t
}

module network_simplex(M : network_simplex_context)(T : tree) = {

  module N = M.N
  -- An edge is defined to be two graph nodes and an edge between them,
  -- with its associated cost vector.
  type edge = (tree.index, tree.index, N.t)

  -- n : number of nodes in the network
  -- m : number of edges in the network
  -- A value of this type will be the ultimate input to the algorithm.
  type weighted_digraph [n][m] = {
      supply : [n]N.t, -- The supply vector, should sum to 0
      edge_vector : [m]edge,
    }

  type direction = #up | #down

  type ns_tree [n][k] = {
      parents : T.structure[n],
      dir : T.data[n] direction,
      depth : T.data[n] i32,
      node_potentials : T.data[n] N.t,
      edge_flows : T.data [n] N.t,
      other_edges : [k]edge
    }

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
   T.structure[(n+m)] =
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
    T.construct Y 0

    
  -- Given a tree on a graph, we can compute the node potentials.
  def compute_node_potentials [n] (ts : T.structure[n]) =
    let parents = T.of T.parent_arc ts in
    let cost = M.tree.map
	       (\(arc, orientation) ->
		  (match orientation
		   case #up -> N.neg (M.cost arc)
		   case #down -> M.cost arc)) parents in
    M.tree.top_down_scan (N.+) ts cost

}
