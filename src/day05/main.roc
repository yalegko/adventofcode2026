import "../../data/day05/input.txt" as input : Str

num = |s| U64.from_str(s) ?? crash "NaN: '${s}'"

# Dec -> Octal conversion.
to_oct : U64 -> Str
to_oct = |n| if (n < 8) n.to_str() else to_oct(n // 8).concat((n % 8).to_str())
expect [1, 8, 17, 1337].map(to_oct) == ["1", "10", "21", "2471"]

# Drop last, but returns "0" instead of "".
bcksp = |s| match Str.drop_last_bytes(s, 1) {
	Ok("") => "0"
	Ok(rest) => rest
	_ => crash "unreachable"
}

# Eval program from the given starting value/
eval : Str, List(Str) -> Str
eval = |start, prog| {
	prog.fold(
		start,
		|acc, term| {
			match term {
				"noop" => acc
				"[oct]" => to_oct(num(acc))
				"[bksp]" => bcksp(acc)
				"[${from}->${to}]" => acc.replace_each(from, to)
				"[/${d}]" => (num(acc) // num(d)).to_str()
				"[*${d}]" => (num(acc) * num(d)).to_str()
				"[${d}]" => if (acc == "0") d else acc.concat(d)
				_ => crash "unreachable: ${term}"
			}
		},
	)
}
expect eval("0", "[9] [bksp]".split_on(" ")) == "0"
expect eval("0", "[9] [oct] [oct]".split_on(" ")) == "13"
expect eval("0", "[9] [*9] [oct]".split_on(" ")) == "121"

# Get cartesian buttons^3 using "noop" as "nothing pressed" and eval.
solve1 : Str -> U64
solve1 = |inp| {
	btns = inp.split_on(" ").append("noop")
	numbers =
		btns.join_map(|a| btns.join_map(|b| btns.map(|c| (a, b, c))))
			|> List.map(
				|(b1, b2, b3)| eval("0", [b1, b2, b3]) |> num,
			)
	Set.from_list(numbers).iter().sum()
}
expect solve1("[9] [*9] [/2] [1->9] [oct] [bksp]") == 4268
expect solve1(input) == 27409

# Press any button until we reach the same result as we seen or screen overflows (== does not change).
dfs : List(Str), Set(Str), Str -> Set(Str)
dfs = |btns, seen, cur| {
	btns.map(|b| eval(cur, [b]))
		.drop_if(|res| res.count_utf8_bytes() > 4)
		.fold(seen, |acc, next|
			if (acc.contains(next)) acc else dfs(btns, acc.insert(next), next))
}

solve2 : Str -> U64
solve2 = |inp| {
	buttons = inp.split_on(" ")
	dfs(buttons, Set.empty(), "0")
		.map(num)
		.iter()
		.sum()
}
expect solve2("[9] [*9] [/2] [1->9] [oct] [bksp]") == 35332647

main! = |_| {
	dbg solve2(input)
	Ok({})
}
