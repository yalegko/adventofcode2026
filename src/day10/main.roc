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

shortest_path_for : Field, Pos -> U64
shortest_path_for = |field, start| {
	var $visited = Set.single(start)
	var $queue = [(start, 0)]
	while !$queue.is_empty() {
		var $next = []
		for ((x, y), d) in $queue {
			if field.get((x, y)) == Ok('S') {
				return d # Found!
			}
			can_go =
				[(x - 1, y), (x + 1, y), (x, y - 1), (x, y + 1)]
					|> List.keep_if(|p| field.get(p) == Ok('.') or field.get(p) == Ok('S'))
					|> List.drop_if(|p| $visited.contains(p))
			$visited = can_go.fold($visited, |acc, p| acc.insert(p))
			$next = $next.concat(can_go.map(|p| (p, d + 1)))
		}
		$queue = $next
	}
	U64.highest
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

main! = |_| {
	dbg parse_field(test1) |> shortest_path_for((1, 12))
	Ok({})
}
