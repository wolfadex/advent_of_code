app [main!] { cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst", roc: "0.1.0" }

import cli.Stdout
import cli.Stderr
import cli.File
import cli.Path

core_colors : List(U8)
core_colors = ['r', 'o', 'y', 'g', 'b', 'v']

color_indicies : Dict(U8, U32)
color_indicies =
	core_colors
		|> List.fold((Dict.empty(), 0), |(d, i), c| (Dict.insert(d, c, i), i + 1))
		|> tuple_first

tuple_first : (a, b) -> a
tuple_first = (|(a, _)| a)

main! = |args| {
	match run!(args) {
		Ok((solution1, solution2)) => {
			Stdout.line!("Part 1: ${solution1 |> Str.inspect}")?
			Stdout.line!("Part 2: ${solution2 |> Str.inspect}")
		}
		Err(ZeroArgsGiven) => {
			_ = Stderr.line!("Error ZeroArgsGiven:\n\tI expected one argument but I got none.\n\tRun the app like this: `roc main.roc -- input.txt`")
			Err(Exit(1))
		}
		Err(FileReadFailed(first_arg, file_err)) => {
			_ = Stderr.line!("Error FileReadFailed:\n\tI tried to read the file at `${first_arg |> Str.inspect}`\n\tBut I got this error: `${file_err |> Str.inspect}`")
			Err(Exit(1))
		}
		Err(err) => Err(err)
	}
}

run! = |args| {
	first_arg = List.get(args, 0) ? |_| ZeroArgsGiven

	reader = File.open_reader!(Path.from_os_str(first_arg)) ? |err| FileReadFailed(first_arg, err)

	var $total = 0.U32
	var $cur = 'r'.U8
	var $inst = []

	for! item in reader.chunks() {
		bytes = item?
		$inst = List.concat($inst, bytes)

		for symbol in bytes {
			if symbol == $cur {
				$total = $total + 6
			} else {
				$total = match (Dict.get(color_indicies, $cur), Dict.get(color_indicies, symbol)) {
					(Ok(ia), Ok(ic)) =>
						if ia < ic {
							($total + (ic - ia))
						} else {
							($total + (6 - (ia - ic)))
						}
					_ => $total
				}
			}
			$cur = symbol
		}
	}
	total2 =
		$inst
			|> List.sort_with(
				|a, b|
					if a == b {
						Same
					} else if a == 'r' {
						Before
					} else if b == 'r' {
						After
					} else if a == 'v' {
						Before
					} else if b == 'v' {
						After
					} else if a == 'b' {
						Before
					}
					else if b == 'b' {
						After
					} else if a == 'g' {
						Before
					}
					else if b == 'g' {
						After
					} else if a == 'y' {
						Before
					}
					else if b == 'y' {
						After
					} else {
						After
					},
			)
			|> distance
	dbg core_colors
	Ok(($total, total2))
}

distance : List(U8) -> U32
distance = |instructions|
	instructions
		|> List.fold(
			(0, 'r'),
			|(total, cur), symbol|
				if symbol == cur {
					(total + 6, cur)
				} else {
					(
						match (Dict.get(color_indicies, cur), Dict.get(color_indicies, symbol)) {
							(Ok(ia), Ok(ic)) =>
								(
									if ia < ic {
										(total + (ic - ia))
									} else {
										(total + (6 - (ia - ic)))
									}
								)
							_ => total
						},
						symbol,
					)
				},
		)
		|> tuple_first
