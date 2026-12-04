import "../../data/day04/input.txt" as input : Str

# Return a map "char -> number of occurences".
frequencies : List(U8) -> Dict(U8, U64)
frequencies = |list|
	list.fold(Dict.empty(), |acc, ch|
		acc.update(ch, |cur| Ok(cur.ok_or(0) + 1)))

# Overlaps tries to match two code parts trating ? as a wildcard return a resulting code where
# wildcards are probably set to the concrete symbols.
overlap : List(U8), List(U8) -> Try(List(U8), [Impossible])
overlap = |code1, code2| {
	List.map2(code1, code2, |c1, c2| (c1, c2))
		.map_try(
			|(c1, c2)|
				match (c1, c2) {
					('?', '?') => Ok('?')
					(v, '?') => Ok(v)
					('?', v) => Ok(v)
					(v, u) if u == v => Ok(v)
					_ => Err(Impossible)
				},
		)
}

overlap_s : Str, Str -> Str # Test helper.
overlap_s = |s1, s2| (overlap(s1.to_utf8(), s2.to_utf8()) ?? []) |> Str.from_utf8_lossy
expect overlap_s("ab", "ac") == ""
expect overlap_s("ab", "ab") == "ab"
expect overlap_s("ab", "??") == "ab"
expect overlap_s("ab", "a?") == "ab"
expect overlap_s("ab", "?b") == "ab"
expect overlap_s("ab", "a") == "a"

# Looks for shortest program to cover all barcode.
best_code_len : Str -> U64
best_code_len = |code| {
	# Program can't be shorter than number of different letters in code.
	min_program_len = frequencies(code.to_utf8()).remove('?').keys().len()
	if min_program_len == 0 {
		return 1 # All ???? hack :D
	}

	# Basically start from "?"*n and look for first such n which allows to cover all the code.
	bcode = code.to_utf8()
	for n in min_program_len..=bcode.len() {
		folded =
			bcode
				|> List.chunks_of(n)
				|> List.fold_try("?".repeat(n).to_utf8(), overlap)
				|> Try.is_ok
		if folded {
			return n
		}
	}
	bcode.len()
}
expect best_code_len("rgbrgbrgbr") == 3
expect best_code_len("?rv") == 2
expect best_code_len("o??v???y") == 5
expect best_code_len("??bg?v??") == 4
expect best_code_len("??b?????") == 1
expect best_code_len("???") == 1

solve1 : Str -> U64
solve1 = |inp| inp.split_on("\n").map(best_code_len).sum()

test1 =
	\\rgbrgbrgbr
	\\?rv
	\\o??v???y
	\\??bg?v??
	\\??b?????
	\\???
expect solve1(test1) == 16

solve2 : Str -> U64
solve2 = |inp| inp.replace_each("\n", "") |> best_code_len

test2 =
	\\rro??
	\\?g
	\\?g???
	\\??r?????
	\\??g?
	\\??
	\\yy?v?o
	\\???v
	\\b?g??
	\\?y??v?or
	\\????r?o
	\\??
	\\?????
	\\?r??v?r
expect solve2(test2) == 16

main! = |_| {
	dbg solve2(input)
	Ok({})
}
