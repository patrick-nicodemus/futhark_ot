import "tree2"

module type network_simplex_context = {
  type node = i64 -- probably an integer between 0 and n-1
  module tree : (tree with index = node)
  module N : numeric
  val num_bits : i32
  val get_bit : i32 -> N.t -> i32
  type direction = #up | #down
  -- type node_potentials[k] = tree.data [k] N.t

  type^ graph [n][e] = {
      supply : [n]N.t,
      num_nodes : i64, -- nodes are indexed 0 - num_nodes-1
      edges : [e](node,node), -- no self-loops, at most one edge from i to j
      cost : node -> node -> N.t
  }

  type spanning_tree_core [n][k] = {
      parents : tree.structure[n],
      directions : tree.data[n] direction,
      unused_edges : [k](i64,i64)
  }

  type ns_tree[n][k] = {
      stc : spanning_tree_core[n][k],
      node_potentials : tree.data[n] N.t
  }
}

module network_simplex(M : network_simplex_context) = {
  module N = M.N -- Numeric foundation
  type index = M.tree.index
  type t = N.t

  import "lib/github.com/diku-dk/sorts/radix_sort"
  import "lib/github.com/diku-dk/segmented/segmented"

  def xor (x: bool) (y: bool) = bool.(x != y)

  -- Given an array b of boolean values,
  -- this function associates to each index i for b
  -- the index i' which marks the beginning of the
  -- contiguous streak of booleans that b[i] belongs to.
  -- If (begin_streak b)[i] = i', then
  -- we have i' <= i, b[i'] = b[k] = b[i] for all i' <= k <= i,
  -- and b[i'-1] = not b[i'] whenever i' > 0.
  def begin_streak [n] (b: [n]bool) : [n]i64 =
    let diffs =
      ([false] ++ map2 xor (map (\i -> b[i]) (0..<(n-1))) (map (\i -> b[i+1])
							       (0..<(n-1)))) :> [n]bool
    in
    let a = map (\i -> if diffs[i] then i else 0) (iota n) in
    segmented_scan (i64.+) (0) diffs a

  def initial_spanning_tree_ot [n][m] (mu: [n]N.t) (nu: [m]N.t)
   : M.spanning_tree_core[(n+m)][(n * m) - (n + m - 1)] =
    let mu_cum = scan (N.+) (N.i32 0) mu in
    let nu_cum = scan (N.+) (N.i32 0) nu in
    -- Here, i is taken as encoding an index in mu (if i < n)
    -- or an index in nu (if i >= m).
    -- f i is the cumulative sum of all values in mu (resp., nu)
    -- occurring strictly before position i in that array.
    let f (i: i64) = -- 
      if i == 0 then (N.i32 0) else
      if i == n then (N.i32 0) else
      if i < n then mu_cum[i-1] else
	nu_cum[(i-n)-1]
    in
    let Y =
      -- X is the numbers 0..<(n+m) sorted according to the cumulative
      -- mass at that point up to the given distributions.
      let X = radix_sort_by_key f (M.num_bits) (M.get_bit) (0..<(n+m)) in
      -- We then say that the parent of node j is the last node in the
      -- other distribution where the cumulative mass is less than that of j.
      begin_streak (map (\i -> i < n) X) |> map (\i -> i64.max 0 (i-1))
    in
    let ts = M.tree.construct Y 0 in
    let dirs = M.tree.of (\i -> if i >= n then M.(#down) else M.(#up)) ts in
    let other_edges =
      tabulate_2d n m (\i j -> (i, n + j))
      |> flatten
      |> filter (\(i,j)-> Y[i] != j)
		:> [(n*m)-(n+m-1)](i64,i64)
    in
    M.({ parents = ts, directions = dirs, unused_edges = other_edges})
    
  -- Given a tree on a graph, we can compute the node potentials.
  def compute_node_potentials [n] (cost : M.node -> M.node -> N.t)
     (ts : M.tree.structure[n]) (directions : M.tree.data[n] M.direction) =
    let cost = M.tree.of (\node -> 
			    let orig_cost = cost node (M.tree.parent ts node) in
			    let direction = M.tree.get node ts directions in
			    match direction
			    case #up -> N.neg orig_cost
			    case #down -> orig_cost
			 ) ts
    in 
    -- let parents = M.tree.of (\node -> (M.parent node, M.cost (M.parent M.node) ) ts in
    -- let cost = M.tree.map
    -- 	       (\(arc, orientation) ->
    -- 		  (match orientation
    -- 		   case #up -> N.neg (M.cost arc)
    -- 		   case #down -> M.cost arc)) parents in
    M.tree.top_down_scan (N.+) ts cost

  def compute_flows [n] (ts: M.tree.structure[n]) (node_potentials: M.tree.data[n] N.t) =
    M.tree.bottom_up_scan (N.+) (N.i32 0) ts node_potentials

  -- n : number of nodes
  type algorithm_state [n] = {
      supply : [n]M.N.t
  }
}
