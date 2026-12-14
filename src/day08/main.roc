generate_naive : Str, U64 -> List(U8)
generate_naive = |seed, len| {
	var $n = 0
	var $res = seed.to_utf8()
	while $res.len() < len {
		fragment = $res.sublist({ start: $n, len: $n + 1 })
		$res = $res.concat(fragment.rev())
		$n = $n + 1
	}
	$res
}

solve1 : Str, U64, U64 -> Str
solve1 = |seed, start, len|
	generate_naive(seed, start + len).sublist({ start: start - 1, len: len })
		|> Str.from_utf8_lossy
expect solve1("abcde", 60, 8) == "dceacbed"
expect solve1("gwcsktvn", 1573, 16) == "ckscvtksgnvtkwks"

# Returns the nubmer of segment in generated password, which contains requested position.
#
# So like find N in `seed_len + 1 + 2 + .. N < pos < ... + N+1`.
segment : U64, U64 -> (U64, U64)
segment = |seed_len, pos| {
	var $n = 0
	var $end = seed_len
	while $end < pos {
		$n = $n + 1
		$end = $end + $n
	}
	($n, $end)
}
expect segment(5, 7) == (2, 8)
expect segment(5, 60) == (10, 60)
expect segment(5, 61) == (11, 71)

# Recursively finds a char at position `idx` of string generated from `seed`.
#
# N.B. Follows problem indexing: from 1 to N (so 1st char in string has index 1).
find_rec : Str, U64 -> U8
find_rec = |seed, idx| {
	# Suboptimal, but easier to debug that way.
	seed_len = Str.count_utf8_bytes(seed)
	if idx <= seed_len {
		return seed.to_utf8().get(idx - 1) ?? crash "unreachable"
	}

	# So idx lies somewhere inside segment `n` which lies till `segment_end`
	(n, segment_end) = segment(seed_len, idx)

	# Index in the previous part of the string where `segment_end - idx` represents string reverse.
	idx_in_segment = segment_end - idx
	# dbg (idx, n, segment_end, idx_in_segment, n + idx_in_segment)

	# Spinup recursion until we get back into seed
	find_rec(seed, n + idx_in_segment)
}
expect find_rec("abcde", 8) == 'b'
expect (1..=41).iter().map(|i| find_rec("abcde", i))
	|> List.from_iter
	|> Str.from_utf8_lossy
	== "abcdeacbedccaedebcaecdebcaaccdebcdeaccdeb"

solve2 : Str, U64, U64 -> Str
solve2 = |seed, start, len|
	(100000000000000 + start..<(100000000000000 + start + len)).iter()
		.map(|i| find_rec(seed, i))
		|> List.from_iter
		|> Str.from_utf8_lossy
expect solve2("abcde", 60, 8) == "edebcaac"

main! = |_| {
	dbg solve2("gwcsktvn", 1573, 16)
	Ok({})
}
