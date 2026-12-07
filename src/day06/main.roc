import "../../data/day06/input.txt" as input : Str

test1 =
	\\7-8
	\\6-9,8
	\\1-4,6
	\\5-7,6,2
	\\9-2,4
	\\3-1
	\\8-3

num = |s| U64.from_str(s) ?? crash "NaN: '${s}'"

connect : Dict(U64, Set(U64)), U64, U64 -> Dict(U64, Set(U64))
connect = |dict, from, to|
	dict.update(
		from,
		|old| match old {
			Ok(set) => Ok(set.insert(to))
			Err(Missing) => Ok(Set.from_list([to]))
		},
	)

parse : Str -> Dict(U64, Set(U64))
parse = |inp| {
	var $res = Dict.empty()
	for line in inp.split_on("\n") {
		kv = line.split_on("-")
		from = num(kv.get(0) ?? crash "invalid format")
		tos = kv.get(1) ?? crash "invalid format"
		for t in tos.split_on(",") {
			to = num(t)
			$res = connect($res, from, to)
			$res = connect($res, to, from)
		}
	}
	$res
}

bfs : Dict(U64, Set(U64)), Dict(U64, U64), List(U64), U64 -> Dict(U64, U64)
bfs = |graph, dists, queue, steps| {
	if queue.is_empty() {
		return dists
	}

	var $queue = []
	var $dists = dists
	for node in queue {
		for next in graph.get(node) ?? Set.empty() {
			if !$dists.contains(next) {
				$dists = $dists.insert(next, steps + 1)
				$queue = $queue.append(next)
			}
		}
	}
	bfs(graph, $dists, $queue, steps + 1)
}

solve1 = |inp, n| {
	# corners == cardinality 2
	# middle == a node with the shortest path from all 4 corners
	graph = parse(inp)
	corners = graph.to_list().keep_if(|(_k, v)| v.len() == 2).map(|(v, _conn)| v)

	# Find distances to all nodes from a corner, filter the ones reachable at exactly `n` steps.
	candidates =
		corners
			.map(
				|c| {
					distances = bfs(graph, Dict.single(c, 0), [c], 0)
					distances.to_list().keep_if(|(_k, v)| v == n).map(|(v, _conn)| v)
				},
			)
			.map(Set.from_list)

	# Intersect all nodes with shortest path of `n` steps.
	first = candidates.get(0) ?? crash "impossible"
	middle =
		candidates
			.drop_first(1)
			.fold(first, |acc, s| acc.intersection(s))

	expect middle.len() == 1
	middle.to_list().get(0) ?? crash "impossible"
}

expect solve1(test1, 2) == 6
expect solve1(input, 40) == 499

main! = |_| {
	dbg parse(input).get(1)

	Ok({})
}
