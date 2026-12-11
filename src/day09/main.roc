import "../../data/day09/input.txt" as input : Str

Field : Dict((I64, I64), U8)

to_field : Str -> Field
to_field = |inp|
	inp.split_on("\n")
		.fold_with_index(Dict.empty(), |dict, line, x|
			line.to_utf8().fold_with_index(dict, |d, c, y|
				d.insert((x.to_i64_wrap(), y.to_i64_wrap()), c)))

cost : Field -> I64
cost = |field|
	field.map(
		|_pos, c| match c {
			'.' | '#' => 0
			'|' => 2
			'-' => 3
			'F' => 5
			'7' => 7
			'L' => 11
			'J' => 13
			_ => crash "unreachable: ${c.to_str()}"
		},
	)
		.fold(0, |acc, (x, y), v| acc + v * ((x + 1) + (y * 1000)))

test1 =
	\\F-7
	\\|#|
	\\L-J
expect test1 |> to_field |> cost == 50104

test2 =
	\\F7F-.....7
	\\|||F..|L..
	\\..||FJL-..
	\\...LJF-..J
	\\L..7#L..-7
	\\F..JF-.F7|
	\\|F7#L..|||
	\\|||F...JLJ
	\\||||..---7
	\\LJLJL----J
expect test2 |> to_field |> cost == 1853455

from_field : Field -> Str
from_field = |field| {
	(maxx, maxy) =
		field.fold((0, 0), |(mx, my), (x, y), _| (I64.max(mx, x), I64.max(my, y)))

	var $res = "\n"
	for x in 0..=maxx {
		for y in 0..=maxy {
			c = (field.get((x, y)) ?? 'x')
			$res = Str.concat($res, Str.from_utf8_lossy([c]))
		}
		$res = Str.concat($res, "\n")
	}
	$res
}

Direction : [Top, Bottom, Left, Right]

can_connect : Field, (I64, I64), Direction -> Bool
can_connect = |field, (x, y), dir| {
	match dir {
		Top => {
			top_cell = field.get((x - 1, y))
			Set.from_list(['.', '|', 'F', '7']).contains(top_cell.ok_or('?'))
		}
		Bottom => {
			bot_cell = field.get((x + 1, y))
			Set.from_list(['.', '|', 'L', 'J']).contains(bot_cell.ok_or('?'))
		}
		Right => {
			right_cell = field.get((x, y + 1))
			Set.from_list(['.', '-', '7', 'J']).contains(right_cell.ok_or('?'))
		}
		Left => {
			left_cell = field.get((x, y - 1))
			Set.from_list(['.', '-', 'F', 'L']).contains(left_cell.ok_or('?'))
		}
	}
}

available_connections : Field, (I64, I64) -> Set(Direction)
available_connections = |field, pos|
	[Top, Bottom, Left, Right]
		|> List.keep_if(|dir| can_connect(field, pos, dir))
		|> Set.from_list

step : (I64, I64), Direction -> (I64, I64)
step = |(x, y), d| match d {
	Top => (x - 1, y)
	Bottom => (x + 1, y)
	Left => (x, y - 1)
	Right => (x, y + 1)
}

deduce_single : Field, (I64, I64) -> U8
deduce_single = |field, pos| {
	var $can_connect_to = available_connections(field, pos)
	if $can_connect_to.len() == 1 {
		return '.'
	}

	# Now we either have the only choice to put a pipe or multiple possiblities BUT we have to
	# connect 2 concrete pipes ignoring dots.
	adjacent_dots =
		[Top, Bottom, Left, Right]
			|> List.keep_if(|d| field.get(step(pos, d)) == Ok('.'))

	if $can_connect_to.len() > 2 {
		$can_connect_to = Set.difference($can_connect_to, Set.from_list(adjacent_dots))
	}
	if $can_connect_to.len() != 2 {
		return '.'
	}

	# Using set just to be able to `==`, should prob have to do a bitmask.
	match $can_connect_to {
		lr if lr == Set.from_list([Left, Right]) => '-'
		tb if tb == Set.from_list([Top, Bottom]) => '|'
		tl if tl == Set.from_list([Top, Left]) => 'J'
		tr if tr == Set.from_list([Top, Right]) => 'L'
		bl if bl == Set.from_list([Bottom, Left]) => '7'
		br if br == Set.from_list([Bottom, Right]) => 'F'
		_ => {
			dbg $can_connect_to
			crash "wtf at (${pos.0.to_str()},${pos.1.to_str()})"
		}
	}
}

deduce : Field -> Field
deduce = |field| {
	(maxx, maxy) =
		field.fold((0, 0), |(mx, my), (x, y), _| (I64.max(mx, x), I64.max(my, y)))

	# Set corners.
	var $field =
		field.insert((0, 0), 'F')
			.insert((maxx, 0), 'L')
			.insert((0, maxy), '7')
			.insert((maxx, maxy), 'J')

	# While we can deduce something -- do it.
	var $prev = Dict.empty()
	while $prev != $field {
		$prev = $field
		$field = $field.map(
			|pos, v| match v {
				'.' => deduce_single($field, pos)
				c => c
			},
		)
	}

	dbg $field |> from_field
	$field
}

test0 =
	\\...#..
	\\......
	\\F...F.
	\\L..7..
	\\......
	\\...#..

res0 =
	\\F-7#F7
	\\L.....
	\\F..JF.
	\\L..7..
	\\F.....
	\\L-J#LJ
expect test0 |> to_field |> deduce == res0 |> to_field

test3 =
	\\..........
	\\.|.F..|...
	\\..|....-..
	\\...L.F-..J
	\\L...#...-.
	\\.....-...|
	\\..7#L..|..
	\\|.........
	\\..||..-.-.
	\\..........
expect test3 |> to_field |> deduce |> cost == 1853455
expect input |> to_field |> deduce |> cost == 7900614718

main! = |_| {
	dbg input |> to_field |> deduce |> cost
	Ok({})
}
