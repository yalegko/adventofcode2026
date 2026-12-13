import "../../data/day12/test.txt" as test : Str
import "../../data/day12/input.txt" as input : Str

Point : (I64, I64)

Field : Dict(Point, Str)

Room : { rec : Field, plain : Field }

name_from_s = |s| match s {
	"Room \"${name}\":" => name
	_ => crash "wrong name format"
}

field_from_s : Str -> Field
field_from_s = |inp|
	inp.split_on("\n")
		.fold_with_index(Dict.empty(), |dict, line, x|
			line.to_utf8().fold_with_index(dict, |d, c, y|
				d.insert((x.to_i64_wrap(), y.to_i64_wrap()), Str.from_utf8_lossy([c]))))

parse : Str -> Dict(Str, Room)
parse = |inp| {
	var $res = Dict.empty()
	for room in inp.split_on("\n\n\n") {
		match room.split_on("\n\n") {
			[name, rec, plain] => {
				$res = $res.insert(
					name_from_s(name),
					{ rec: field_from_s(rec), plain: field_from_s(plain) },
				)
			}
			_ => crash "unreachable"
		}
	}
	$res
}

# `neighbors` returns distances to the given point neighbours.
dijkstra = |neighbors, src| {
	var $done = Set.empty()
	var $dist = Dict.single(src, 0.U64)
	while True {
		# Find the shortest path to any of the yet undone nodes.
		var $best = Err(None)
		for (n, dist) in $dist.drop_if(|(n, _)| $done.contains(n)) {
			match $best {
				Ok((_, best)) if best <= dist => {
					# Worse result. Do nothing
				}
				_ => {
					$best = Ok((n, dist))
				}
			}
		}
		# Check whether we can improve any of the prev results using that path.
		match $best {
			Err(None) => {
				return $dist
			}
			Ok((node, best)) => {
				$done = $done.insert(node)
				for (v, w) in neighbors(node) {
					if best + w < ($dist.get(v) ?? U64.highest) {
						$dist = $dist.insert(v, best + w)
					}
				}
			}
		}
	}
}

Dir : [N, S, W, E]

step : Point, Dir -> Point
step = |(x, y), dir| match dir {
	N => (x - 1, y)
	S => (x + 1, y)
	W => (x, y - 1)
	E => (x, y + 1)
}

opposite : Dir -> Dir
opposite = |d| match d {
	N => S
	S => N
	W => E
	E => W
}

# How long to walk from 1 door to another (if possible) using the given `neighbours` func.
room_distance = |neighbours, doors| {
	var $dists = Dict.empty()
	for (entrance, entrance_door) in doors {
		from_entracne_to_all = dijkstra(neighbours, entrance)
		for (exit, exit_door) in doors {
			match from_entracne_to_all.get(exit) {
				Ok(d) if d != 0 => {
					$dists = $dists.insert((entrance_door, exit_door), d)
				}
				_ => {}
			}
		}
	}
	$dists
}

# Given a room returns a closure which generates possible paths for a given cell
mundane_neighbours : Room -> (Point -> List((Point, U64)))
mundane_neighbours = |room| {
	|src| {
		[N, S, W, E]
			|> List.map(|d| step(src, d))
			|> List.keep_if(|p| room.plain.get(p) == Ok("."))
			|> List.map(|p| (p, 1))
	}
}

# We are staying at the `cell` near its `dir` door (like cell (x,y) door at N).
#
# From here we can
#   1) go throught that door to another room (costs a 1 cell)
# 	2) go to another door of the same room (costs a distance saved at `prev`)
#
# `dists` maps room name into (Dir, Dir) distances (e.g. how long to cross from Dir to Dir).
#
# Returns  a function which by Point coord and a side (Dir) we are staying at returns next paths.
rec_neighbours : Dict(Str, Dict((Dir, Dir), U64)), Room -> ((Point, Dir) -> List(((Point, Dir), U64)))
rec_neighbours = |dists, room| {
	|(cell, entrance)| {
		underlying_room = room.rec.get(cell) ?? crash "cell outside the room"
		underlying_dsts = dists.get(underlying_room) ?? crash "no such room"

		# 1) step through the door at `entrance` into another room
		next = step(cell, entrance)
		next_room =
			if (room.rec.contains(next))
				[((next, opposite(entrance)), 1)]
			else
				[]

		# 2) cross the room itself from the `entrance` up to another `exit`
		inside =
			[N, S, W, E].keep_oks(
				|exit|
					underlying_dsts.get((entrance, exit))
						.map_ok(|dist| ((cell, exit), dist)),
			)

		next_room.concat(inside)
	}
}

solve = |inp| {
	rooms = parse(inp)
	t_room = rooms.get("T") ?? crash "no T room"

	size = t_room.plain.keys().count_if(|(row, _)| row == 0).to_i64_wrap()
	mid = size // 2
	last = size - 1
	entrances = [
		((0, mid), N),
		((mid, 0), W),
		((mid, last), E),
		((last, mid), S),
	]

	var $rec_dists = Dict.empty()
	for (name, room) in rooms {
		$rec_dists = $rec_dists.insert(name, room_distance(mundane_neighbours(room), entrances))
	}

	rec_doors = entrances.map(|(p, d)| ((p, d), d))
	for _ in 0..<8 {
		prev = $rec_dists
		$rec_dists = rooms.fold(Dict.empty(), |acc, name, room|
			acc.insert(name, room_distance(rec_neighbours(prev, room), rec_doors)))
	}

	# Now find the best door to enter and exit this damn labirint.
	var $best = U64.highest
	for row in 0..=last {
		all = dijkstra(rec_neighbours($rec_dists, t_room), ((row, 0), W))
		for exit_row in 0..=last {
			$best = U64.min($best, all.get(((exit_row, last), E)) ?? U64.highest)
		}
	}
	$best
}
expect solve(test) == 19472200

main! = |_| {
	dbg solve(input)

	Ok({})
}
