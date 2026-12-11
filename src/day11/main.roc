
test1 =
	\\acc = acc + 48 if acc < 460
	\\acc = 1538 - acc
	\\acc = 2109 - acc if acc > 1055
	\\acc = acc + 513
	\\acc = acc + -8 if acc > 1554
	\\acc = 3937 - acc
	\\acc = 4773 - acc if acc > 2385
	\\acc = acc + 1 if acc > 2380
	\\acc = 4765 - acc if acc < 2382
	\\acc = acc + -1 if acc < 2384
	\\acc = 4769 - acc if acc < 2385
	\\acc = acc + -359

num = |s| I64.from_str(s) ?? crash "NaN: '${s}'"

eval : I64, Str -> I64
eval = |acc, expr| match expr {
	"${head} if acc ${sign} ${v}" =>
		if sign == "<" and acc < num(v) or sign == ">" and acc > num(v) {
			eval(acc, head)
		} else {
			acc
		}
	"acc = acc + ${v}" => acc + num(v)
	"acc = ${v} - acc" => num(v) - acc
	_ => crash "unreachable pattern ${expr}"
}

import "../../data/day11/input.txt" as input : Str

solve1 : Str -> I64
solve1 = |inp|
	inp.split_on("\n")
		.fold(2026, eval)
expect solve1(test1) == 3545

nonempty_range = |(a, b)| if a <= b {
	[(a, b)]
} else {
	[]
}

# [a, b) <> v
split_on_cond : (I64, I64), Str, I64 -> { yes : List((I64, I64)), no : List((I64, I64)) }
split_on_cond = |(lo, hi), sign, v| {
	match sign {
		"<" => { yes: nonempty_range((lo, hi.min(v - 1))), no: nonempty_range((lo.max(v), hi)) }
		">" => { yes: nonempty_range((lo.max(v + 1), hi)), no: nonempty_range((lo, hi.min(v))) }
		_ => crash "unreachable"
	}
}

merge : List((I64, I64)) -> List((I64, I64))
merge = |ranges|
	ranges
		.sort_by(|r| r.0)
		.fold(
			[],
			|acc, (lo, hi)| match acc {
				[.. as head, (lastlo, lasthi)]
				if lo <= lasthi + 1 => head.append((lastlo, I64.max(lasthi, hi)))
				_ => acc.append((lo, hi))
			},
		)

eval_inverted : (I64, I64), Str -> List((I64, I64))
eval_inverted = |(a, b), expr| match expr {
	"${head} if acc ${sign} ${v}" => {
		val = num(v)
		acc = (a, b)
		eval_inverted(acc, head)
			|> List.join_map(|preimage| split_on_cond(preimage, sign, val).yes)
			|> List.concat(split_on_cond(acc, sign, val).no)
	}
	"acc = acc + ${v}" => List.single((a - num(v), b - num(v)))
	"acc = ${v} - acc" => List.single((num(v) - b, num(v) - a))
	_ => crash "unreachable pattern ${expr}"
}

solve2 : Str -> I64
solve2 = |inp|
	inp
		.split_on("\n")
		.rev()
		.fold(
			[(2026, 2026)],
			|rngs, expr|
				rngs.join_map(|rng| eval_inverted(rng, expr))
					|> merge,
		)
		.map(|rng| rng.1 - rng.0 + 1)
		.sum()
expect solve2(test1) == 40

main! = |_| {
	dbg solve2(input)
	Ok({})
}
