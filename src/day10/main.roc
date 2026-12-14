Pos : (I64, I64)

Field : Dict(Pos, U8)

parse_field : Str -> Field
parse_field = |inp|
	Str.split_on(inp, "\n")
		.fold_with_index(Dict.empty(), |acc, line, x|
			line.trim().to_utf8().fold_with_index(acc, |a, c, y|
				a.insert((x.to_i64_wrap(), y.to_i64_wrap()), c)))

adjacent : Pos -> List(Pos)
adjacent = |(x, y)|
	[(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]

bfs : Field, Pos -> Dict(Pos, U64)
bfs = |field, start| {
	var $queue = [(start, 0)]
	var $dists = Dict.single(start, 0)
	while !$queue.is_empty() {
		var $next = []
		for ((x, y), d) in $queue {
			can_go =
				[(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]
					|> List.keep_if(|p| field.get(p).ok_or('#') != '#')
					|> List.drop_if(|p| $dists.contains(p))
			$dists = can_go.fold($dists, |acc, p| acc.insert(p, d + 1))
			$next = $next.concat(can_go.map(|p| (p, d + 1)))
		}
		$queue = $next
	}
	$dists
}

shortest_path_for : Field, Pos -> U64
shortest_path_for = |field, start| {
	bfs(field, start).to_list()
		.find_first(|(pos, _dist)| field.get(pos) == Ok('S'))
		.map_ok(|(_, dist)| dist) ?? crash "no shelter?!"
}

test1 =
	\\ ###################
	\\ #@#...#@....#@....#
	\\ #.#.#.#.###.#.#####
	\\ #...#.#.#.#.#.#...#
	\\ #.#####.#.#.#.#.#.#
	\\ #....S#...#S#...#S#
	\\ ###################
expect parse_field(test1).get((1, 1)) == Ok('@')
expect parse_field(test1) |> shortest_path_for((1, 1)) == 8
expect parse_field(test1) |> shortest_path_for((1, 7)) == 8
expect parse_field(test1) |> shortest_path_for((1, 13)) == 12

solve1_single : Field -> U64
solve1_single = |field|
	field.keys()
		.keep_if(|p| field.get(p) == Ok('@'))
		.map(|r| shortest_path_for(field, r))
		.sum()

solve1 : Str -> U64
solve1 = |inp|
	inp.split_on("\n\n")
		.map(parse_field)
		.map(solve1_single)
		.fold(1, |acc, v| acc * v)

import "../../data/day10/test.txt" as test : Str
import "../../data/day10/input.txt" as input : Str
expect solve1(test) == 48384
expect solve1(input) == 74370816000

mb_step : Field, Pos -> Try(Pos, [NahWeStay])
mb_step = |field, p|
	if (field.get(p).ok_or('#') != '#')
		Ok(p)
	else
		Err(NahWeStay)

pq_push : Dict(U64, List(el)), el, U64 -> Dict(U64, List(el))
pq_push = |pq, p, prio|
	pq.update(prio, |bucket| Ok((bucket ?? []).append(p)))

pq_pop : Dict(U64, List(el)) -> (Dict(U64, List(el)), Try(el, [ListWasEmpty]))
pq_pop = |pq| match pq.keys().min() {
	Err(_) => (pq, Err(ListWasEmpty))
	Ok(prio) =>
		match pq.get(prio) {
			Ok([next]) => (pq.remove(prio), Ok(next))
			Ok([.. as rest, next]) => (pq.insert(prio, rest), Ok(next))
			_ => crash "buckets are never empty"
		}
}

astar : Field, List(Pos) -> U64
astar = |field, starts| {
	# As A* heuristics we use max bots distance to their shelters.
	dists_to_finish =
		field.keys().keep_if(|p| field.get(p) == Ok('S'))
			.fold(Dict.empty(), |acc, p| acc.insert_all(bfs(field, p)))
	heur = |poses|
		poses.map(|p| dists_to_finish.get(p) ?? 0).max() ?? crash "unkown cell"

	var $visited = Set.empty()
	var $distances = Dict.single(starts, 0)
	var $pq = pq_push(Dict.empty(), (starts, 0), 0)
	while !$pq.is_empty() {
		($pq, mbcur) = pq_pop($pq)

		# We finish when all of the bots are sitting in `S`.
		(cur, cur_dist) = mbcur ?? crash "empty queue"
		if cur.all(|p| field.get(p) == Ok('S')) {
			return cur_dist
		}

		if !$visited.contains(cur) {
			$visited = $visited.insert(cur)

			# For each possible step move every bot (if it can) and push to queue if we reached that
			# combined position with a better distance so far.
			for (dx, dy) in [(0, 1), (1, 0), (0, -1), (-1, 0)] {
				next =
					cur.map(|(x, y)| mb_step(field, (x + dx, y + dy)).ok_or((x, y)))

				next_dist = cur_dist + 1
				known_dist = $distances.get(next).ok_or(U64.highest)
				if next_dist < known_dist {
					$distances = $distances.insert(next, next_dist)
					$pq = pq_push($pq, (next, next_dist), next_dist + heur(next))
				}
			}
		}
	}

	crash "not found :["
}

solve2_single : Str -> U64
solve2_single = |inp| {
	field = parse_field(inp)
	astar(field, field.keys().keep_if(|p| field.get(p) == Ok('@')))
}
expect solve2_single(test1) == 21

test2 =
	\\#########################
	\\#@..#.#@....#@..#.#@....#
	\\#.###.#.#####.#.#.#####.#
	\\#.....#.#...#.#.#.#.#...#
	\\#####.#.#.###.###.#.#.###
	\\#....S#....S#....S#....S#
	\\#########################
expect solve2_single(test2) == 16

main! = |args| {
	# Branch on a runtime value so the compiler can't fold this at build time.
	inp = if (args.len() > 1000) "" else input
	dbg inp.split_on("\n\n")
		.map(solve2_single)
		.fold(1, |acc, v| acc * v)
	Ok({})
}
