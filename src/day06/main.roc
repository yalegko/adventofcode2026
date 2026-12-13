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

bfs : Dict(U64, Set(U64)), Dict(U64, I64), List(U64), I64 -> Dict(U64, I64)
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

solve2 : Str, { n : I64, tgt : U64, real_coords : List((U64, (I64, I64))) } -> (I64, I64)
solve2 = |inp, problem| {
	graph = parse(inp)

	# Corners
	corners = graph.to_list().keep_if(|(_k, v)| v.len() == 2).map(|(v, _conn)| v)

	# Pick any corner and run BFS from that corner to find any neighbour (not opposite).
	for zero in corners {
		zero_dists = bfs(graph, Dict.single(zero, 0), [zero], 0)

		possible_seconds = zero_dists.keep_if(|(_, d)| d == problem.n).keys()
		for second in possible_seconds {
			second_dists = bfs(graph, Dict.single(second, 0), [second], 0)

			# Having this two corners and we can measure distances to any point on the map an get it's (x,y) like
			# 	d0 = x + y
			# 	ds = (n - x) + y
			# 	=>
			# 	x = (d0 − ds + n) / 2
			# 	y = (d0 + ds − n) / 2
			coords = graph.keys().fold(
				Dict.empty(),
				|acc, id| {
					d0 = zero_dists.get(id) ?? crash "can't find ${id.to_str()}"
					ds = second_dists.get(id) ?? crash "can't find ${id.to_str()}"

					acc.insert(id, ((d0 - ds + problem.n) / 2, (d0 + ds - problem.n) / 2))
				},
			)

			# Now we want to map our coordinates into the given system.
			# If all 3 points have the same offset from our coords then we guessed the right rotation and found an answer.
			deltas = problem.real_coords.map(
				|(id, (x, y))| {
					(myx, myy) = coords.get(id) ?? crash "can't find ${id.to_str()}"
					(x - myx, y - myy)
				},
			)
			if Set.from_list(deltas).len() == 1 {
				(dx, dy) = deltas.first() ?? crash "unreachable"
				(rx, ry) = coords.get(problem.tgt) ?? crash "unreachable"
				return (rx + dx, ry + dy)
			}
		}
	}
	crash "can find rotation"
}
expect solve2(
	test1,
	{
		n: 2,
		tgt: 7,
		real_coords: [
			(1, (11, 20)),
			(2, (10, 22)),
			(3, (12, 20)),
		],
	},
) == (12, 22)

main! = |_| {
	dbg solve2(
		input,
		{
			n: 40,
			tgt: 2026,
			real_coords: [
				(1, (47, 30)),
				(2, (29, 59)),
				(3, (56, 35)),
			],
		},
	)
	Ok({})
}
