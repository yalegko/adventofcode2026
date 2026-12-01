import "../../data/day01/test.txt" as test_input : Str
import "../../data/day01/input.txt" as input : Str

parse = |content| {
	content
		|> Str.split_on("\n")
		|> List.keep_oks(U64.from_str)
}

counts = |numbers| {
	numbers
		|> List.fold(
			Dict.empty(),
			|acc, x| {
				acc.update(x, |cur| Ok(cur.ok_or(0) + 1))
			},
		)
}

solve = |content, sorter| {
	content
		|> parse
		|> counts
		|> Dict.to_list
		|> List.sort_by_reversed(sorter)
		|> List.take_first(3)
		|> List.fold(1, |acc, (num, _counter)| acc * num)
}

expect parse(test_input).len() == 21
expect parse(test_input) |> counts |> Dict.get(57) == Ok(6)
expect parse(input).len() == 1990

solve1 = |content| solve(content, |(_v, count)| count)
expect solve1(test_input) == 186276
expect solve1(input) == 689672100

solve2 = |content| solve(content, |(_v, count)| -count)
expect solve2(test_input) == 193050
expect solve2(input) == 157068288

main! = |_| {
	dbg solve2(input)
	Ok({})
}
