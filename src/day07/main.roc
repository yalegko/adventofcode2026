import "../../data/day07/input.txt" as input : Str

test1 =
	\\A is at 10606,13707
	\\B is +17,-161 from A
	\\C is -91,+60 from D
	\\E is at 10379,13888
	\\G is +0,-0 from H
	\\SHOVEL is between F and C
	\\F is at 9960,13817
	\\D is between E and B

# Either exact coordinates pair or directions from some other point with given deltas.
Waypoint : [Exact(I64, I64), Directions(Str, I64, I64), Between(Str, Str)]

num = |s| I64.from_str(s) ?? crash "NaN: '${s}'"

upsert : Dict(Str, List(Waypoint)), Str, Waypoint -> Dict(Str, List(Waypoint))
upsert = |dict, label, w|
	dict.update(label, |old| Ok((old ?? []).append(w)))

parse : Str -> Dict(Str, List(Waypoint))
parse = |inp| {
	inp.split_on("\n")
		.fold(
			Dict.empty(),
			|res, line| match line {
				"${wp} is at ${x},${y}" => upsert(res, wp, Exact(num(x), num(y)))
				"${wp} is between ${a} and ${b}" => upsert(res, wp, Between(a, b))
				"${wp} is ${x},${y} from ${nbor}" => upsert(res, wp, Directions(nbor, num(x), num(y)))
				_ => crash "unespected line format: ${line}"
			},
		)
}

find : Dict(Str, List(Waypoint)), Str -> Try((I64, I64), [NOWAY])
find = |graph, target| {
	(graph.get(target) ?? [])
		.keep_oks(
			|wp| match wp {
				Exact(x, y) => Ok((x, y))
				Directions(from, dx, dy) => {
					(x, y) = find(graph, from)?
					Ok((x + dx, y + dy))
				}
				Between(a, b) => {
					(ax, ay) = find(graph, a)?
					(bx, by) = find(graph, b)?
					Ok(((ax + bx) // 2, (ay + by) // 2))
				}
			},
		)
		.first()
		.map_err(|_| NOWAY)
}
expect parse(test1) |> find("G") == Err(NOWAY)
expect parse(test1) |> find("SHOVEL") == Ok((10185, 13797))
expect parse(input) |> find("SHOVEL") == Ok((10976, 14391))

Row : { coefs : Dict(Str, Dec), cx : Dec, cy : Dec }

# Divide the whole row so that `v` gets coefficient 1.
normalize : Row, Str -> Row
normalize = |r, v| {
	c = r.coefs.get(v) ?? crash "no ${v} in eq"
	{ coefs: r.coefs.map(|_, a| a / c), cx: r.cx / c, cy: r.cy / c }
}

# Simplify `eq` using another equation normalized for `var_name`
#
# E.g subtract `1 * var_name + rest = (x,y)` from the given `eq`.
simlpify : Row, Str, Row -> Row
simlpify = |eq, var_name, name_normalized_row| match eq.coefs.get(var_name) {
	Err(_) => eq # eq does not depent from `var_name`
	Ok(c) => {
		coefs = name_normalized_row.coefs.fold(
			eq.coefs,
			|acc, v, cv| {
				match (acc.get(v) ?? 0) - c * cv {
					0 => acc.remove(v)
					new => acc.insert(v, new)
				}
			},
		)
		{ coefs, cx: eq.cx - c * name_normalized_row.cx, cy: eq.cy - c * name_normalized_row.cy }
	}
}

solve2! : Str => Str
solve2! = |inp| {
	graph = parse(inp)

	# Create a linear eqautions system, e.g. `coeffs * vars == (cx,cy)`
	$equations : List(Row)
	var $equations = []
	for (id, rels) in graph {
		for rel in rels {
			$equations = $equations.append(
				match rel {
					Exact(x, y) => { coefs: Dict.from_list([(id, 1)]), cx: x.to_dec(), cy: y.to_dec() }
					Directions(from, dx, dy) => { coefs: Dict.from_list([(id, 1), (from, -1)]), cx: dx.to_dec(), cy: dy.to_dec() }
					Between(a, b) => { coefs: Dict.from_list([(id, 2), (a, -1), (b, -1)]), cx: 0, cy: 0 }
				},
			)
		}
	}

	# Walk through eqations and do substitutions from solved for each one.
	$solved : Dict(Str, Row)
	var $solved = Dict.empty()
	for eq in $equations {
		# Simplify current equation with known rows.
		var $cur = eq
		for id in eq.coefs.keys() {
			$cur = match $solved.get(id) {
				Ok(row) => simlpify($cur, id, row)
				Err(KeyNotFound) => $cur
			}
		}

		# Select any variable we have unsolved in that eq and normalize + substitue it.
		$solved = match $cur.coefs.keys().first() {
			Err(ListWasEmpty) => $solved
			Ok(name) => {
				normalized = normalize($cur, name)
				$solved
					.map(|_, s| simlpify(s, name, normalized))
					.insert(name, normalized)
			}
		}
	}

	{ cx, cy, .. } = $solved.get("X") ?? crash "unsolved"
	x = cx.to_u64_try() ?? crash "NaN X"
	y = cy.to_u64_try() ?? crash "NaN Y"
	"${x.to_str()},${y.to_str()}"
}

main! = |_| {
	dbg solve2!(input)
	Ok({})
}
