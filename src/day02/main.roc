import "../../data/day02/input.txt" as input : Str

Char : U8 # Type alias

base_map = "roygbv".to_utf8()

field_at = |i| base_map.get_wrap(i) ?? crash "empty map"

# Looks for next occurence of symbol `next` on the map starting from `pos`.
find_next : U64, Char -> U64
find_next = |pos, next| {
	var $p = pos + 1
	while field_at($p) != next {
		$p = $p + 1
	}
	$p
}
expect find_next(0, 'o') == 1
expect find_next(0, 'y') == 2
expect find_next(0, 'r') == base_map.len() # wrap

# Return position on the field after running `program`.
execute : Str -> U64
execute = |program| {
	program
		|> Str.to_utf8
		|> List.fold(0, find_next)
}
expect execute("roygbv") == 11
expect execute("vbgyor") == 30
expect execute("vvvvvv") == 35
expect execute(input) == 3926

# Return a map "char -> number of occurences".
frequencies : List(Char) -> Dict(Char, U64)
frequencies = |list|
	list.fold(Dict.empty(), |acc, ch|
		acc.update(ch, |cur| Ok(cur.ok_or(0) + 1)))

# Given moving budget and a position finds a best next position to jump.
find_next_best : Dict(Char, U64), U64 -> U64
find_next_best = |budget, cur_pos| {
	# TODO: obv can pre-calculate this for every "current" char, but who cares..
	budget.to_list()
		.keep_if(|(_c, count)| count > 0)
		.map(|(c, _)| find_next(cur_pos, c))
		.max()
		?? crash "cant be empty"
}

# Finds the farthest point we can reach rearranging given program.
#
# TODO: I'm feeling we can just use some math trick over the `freqs`, but ig we learning sytax for now.
best_program_score : Str -> U64
best_program_score = |program| {
	moves = program.to_utf8()
	var $pos = 0
	var $freqs = frequencies(moves)
	for _ in moves {
		$pos = find_next_best($freqs, $pos)
		$freqs = $freqs.update(
			field_at($pos),
			|c| c.map_ok(|v| v - 1),
		)
	}
	$pos
}
expect best_program_score("vrvbvg") == 33
expect best_program_score("groovyyoyo") == 55
expect best_program_score("roygbvroygbvroygbv") == 103
expect best_program_score(input) == 6259

main! = |_| {
	dbg best_program_score(input)
	Ok({})
}
