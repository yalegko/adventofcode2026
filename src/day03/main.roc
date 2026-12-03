import "../../data/day03/input.txt" as input : Str

field : Str -> List(List(U8))
field = |s| s.split_on("\n").map(Str.to_utf8)

at : List(List(U8)), (U64, U64) -> Try(U8, [OutOfBounds])
at = |f, (x, y)| f.get(x)?.get(y)

iter_coords : U64, U64 -> Iter((U64, U64))
iter_coords = |n, m| (0..<n * m).iter().map(|x| (x // m, x % m))

num_squares : Str -> U64
num_squares = |s| {
	f = field(s)
	(n, m) = (f.len(), f.get(0).ok_or([]).len())

	possible_corners =
		iter_coords(n, m)
			|> Iter.keep_if(|pos| at(f, pos) == Ok('#'))

	var $squares = 0
	for (x, y) in possible_corners {
		max_delta = U64.min(n - x, m - y)
		for d in 1..<max_delta {
			is_square =
				[(x, y), (x + d, y), (x, y + d), (x + d, y + d)]
					|> List.all(|pos| at(f, pos) == Ok('#'))

			$squares = if (is_square) $squares + 1 else $squares
		}
	}
	$squares
}

test1 =
	\\ #.###
	\\ .##.#
	\\ ##.##
	\\ .#.#.
	\\ .##.#
expect num_squares(test1) == 1

test2 =
	\\ #####
	\\ #####
	\\ #####
	\\ #####
	\\ #####
expect num_squares(test2) == 30
expect num_squares(input) == 402

num_rotated_squares : Str -> U64
num_rotated_squares = |s| {
	f = field(s)
	(n, m) = (f.len(), f.get(0).ok_or([]).len())

	var $squares = 0
	for (x, y) in iter_coords(n, m) {
		max_delta = U64.min(n - x, m - y)
		for d in 1..<max_delta {
			for r in 0..<d {
				is_square =
					[(x + r, y), (x + d, y + r), (x + d - r, y + d), (x, y + d - r)]
						|> List.all(|pos| at(f, pos) == Ok('#'))

				$squares = if (is_square) $squares + 1 else $squares
			}
		}
	}
	$squares
}

expect num_rotated_squares(test1) == 5

test3 =
	\\ ..#....
	\\ ....#..
	\\ .#....#
	\\ ...#...
	\\ #....#.
	\\ ..#....
	\\ ....#..
expect num_rotated_squares(test3) == 6

test4 =
	\\ #######
	\\ #######
	\\ #######
	\\ #######
	\\ #######
	\\ #######
	\\ #######
expect num_rotated_squares(test4) == 196

main! = |_| {
	# dbg num_rotated_squares(input)
	Ok({})
}
