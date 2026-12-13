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

step : (I64, I64), Direction -> (I64, I64)
step = |(x, y), d| match d {
	Top => (x - 1, y)
	Bottom => (x + 1, y)
	Left => (x, y - 1)
	Right => (x, y + 1)
}

Verdict : [Yes, No, Unknown]

# Return `Unknown` for empty spaces and decides Yes/No on already set cells.
can_connect : Field, (I64, I64), Direction -> Verdict
can_connect = |field, pos, dir| {
	next = field.get((step(pos, dir)))
	match next {
		Ok('.') => return Unknown
		Err(KeyNotFound) => return No
		_ => {}
	}
	can = match dir {
		Top => {
			['|', 'F', '7'].contains(next.ok_or('?'))
		}
		Bottom => {
			['|', 'L', 'J'].contains(next.ok_or('?'))
		}
		Right => {
			['-', '7', 'J'].contains(next.ok_or('?'))
		}
		Left => {
			['-', 'F', 'L'].contains(next.ok_or('?'))
		}
	}
	if (can) Yes else No
}

# Returns a wire exactly matching two given connections.
get_exact_connection : Set(Direction) -> U8
get_exact_connection = |conns| match conns {
	lr if lr == Set.from_list([Left, Right]) => '-'
	tb if tb == Set.from_list([Top, Bottom]) => '|'
	tl if tl == Set.from_list([Top, Left]) => 'J'
	tr if tr == Set.from_list([Top, Right]) => 'L'
	bl if bl == Set.from_list([Bottom, Left]) => '7'
	br if br == Set.from_list([Bottom, Right]) => 'F'
	_ => {
		dbg conns
		crash "wtf are that conns ^^^"
	}
}

deduce_connection : Field, (I64, I64) -> U8
deduce_connection = |field, pos| {
	# Just guard to simplify map calls. Do not deduce on non-empty cells.
	cur = field.get(pos) ?? crash "out of bound somehow"
	if cur != '.' {
		return cur
	}

	# Map connection availability into the directions (e.g. "Yes -> [Left, Right]").
	var $connections = Dict.empty()
	for d in [Top, Bottom, Left, Right] {
		verdict = can_connect(field, pos, d)
		$connections = $connections.update(verdict, |old| Ok((old ?? []).append(d)))
	}

	yess = $connections.get(Yes).ok_or([])
	if yess.len() == 2 {
		return get_exact_connection(Set.from_list(yess))
	}

	nos = $connections.get(No).ok_or([]) |> Set.from_list
	if nos.len() == 2 {
		then_yes = [Top, Bottom, Left, Right].drop_if(|d| nos.contains(d))
		return get_exact_connection(Set.from_list(then_yes))
	}

	# Can't deduce yet.
	cur
}

deduce1 : Field -> Field
deduce1 = |field| {
	var $field = field
	var $prev = Dict.empty()
	while $prev != $field {
		$prev = $field
		$field = $field.map(|pos, _v| deduce_connection($field, pos))
	}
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
expect test0 |> to_field |> deduce1 == res0 |> to_field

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
expect test3 |> to_field |> deduce1 |> cost == 1853455
expect input |> to_field |> deduce1 |> cost == 7900614718

connects_to : U8 -> List(Direction)
connects_to = |c| match c {
	'.' => [Top, Bottom, Left, Right]
	'-' => [Left, Right]
	'|' => [Top, Bottom]
	'J' => [Top, Left]
	'L' => [Top, Right]
	'7' => [Bottom, Left]
	'F' => [Bottom, Right]
	_ => []
}

has_loop_at : Field, (I64, I64) -> Bool
has_loop_at = |field, start| {
	connections = |p| {
		c = field.get(p) ?? crash "out of bounds"
		connects_to(c)
			.map(|d| step(p, d))
	}

	var $steps = 1
	var $prev = start
	var $cur = connections(start).first() ?? crash "can be empty"
	while $cur != start {
		if field.get($cur) == Ok('.') {
			return False
		}
		$steps = $steps + 1
		next = connections($cur).drop_if(|p| p == $prev)
		$prev = $cur
		$cur = next.first() ?? crash "can be empty"
	}

	max_steps = field.to_list().count_if(|(_, c)| c != '#')
	if $steps == max_steps {
		return False # Whole-field loop is good, mkey?
	}
	True
}

# Same as deduce1 but also forbids a character if it forms a loop.
deduce2 : Field -> Try(Field, [Contradiction])
deduce2 = |field| {
	var $field = field
	var $prev = Dict.empty()
	while $prev != $field {
		$prev = $field
		for pos in $field.keep_if(|(_, c)| c == '.').keys() {
			new = deduce_connection($field, pos)
			$field = $field.insert(pos, new)
			if new != '.' and has_loop_at($field, pos) {
				return Err(Contradiction)
			}
		}
	}
	Ok($field)
}

guess : Field, (I64, I64) -> List(U8)
guess = |field, pos| {
	['|', '-', 'J', 'L', '7', 'F']
		|> List.keep_if(
			|pipe| {
				allowed = connects_to(pipe)
				[Top, Bottom, Left, Right].all(
					|d| {
						verdict = can_connect(field, pos, d)
						if (allowed.contains(d)) verdict != No else verdict != Yes
					},
				)
			},
		)
}

deduce_rec : Field -> Try(Field, [Contradiction])
deduce_rec = |field| {
	dots = field.keep_if(|(_pos, c)| c == '.')
	if dots.len() == 0 {
		return Ok(field)
	}

	(dot, best_guesses) =
		dots.keys()
			.map(|p| (p, guess(field, p)))
			.sort_by(|(_p, guesses)| guesses.len())
			.first() ?? crash "certanly have some"
	for pipe in best_guesses {
		guessed = field.insert(dot, pipe)
		if !has_loop_at(guessed, dot) {
			next = guessed
				|> deduce2
				|> Try.map_ok(deduce_rec)
			match next {
				Ok(Ok(f)) => return Ok(f)
				_ => {}
			}
		}
	}
	Err(Contradiction)
}

solve2 = |inp| {
	# Deduce everything possible w/o guessing like in part 1.
	field = inp |> to_field |> deduce1

	# Then fill a field using recursive guesses
	res = field |> deduce_rec ?? crash "contradiction?!"
	res |> cost
}
expect solve2(test0) == 662985
expect solve2(test3) == 2663193

main! = |_| {
	f = input |> to_field |> deduce2 ?? crash "contra"
	next = f |> deduce_rec ?? crash "contradiction?!"

	dbg next |> from_field
	dbg next |> cost

	Ok({})
}
