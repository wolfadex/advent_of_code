app [main!] { cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst", roc: "0.1.0" }

# Just me playing with inlining the solution

import cli.Stdout
import cli.Stderr
import cli.File
import cli.Path
import "../../inputs/day02.txt" as instructions : List(U8)

coreColors : List(U8)
coreColors = ['r', 'o', 'y', 'g', 'b', 'v']

indexes : Dict(U8, U32)
indexes =
	coreColors
		|> List.fold((Dict.empty(), 0), |(d, i), c| (Dict.insert(d, c, i), i + 1))
		|> tupleFirst

tupleFirst : (a, b) -> a
tupleFirst = (|(a, _)| a)

distance : U32
distance =
	instructions
		|> List.fold(
			(0, 'r'),
			|(total, cur), symbol|
				if symbol == cur {
					(total + 6, cur)
				} else {
					(
						match (Dict.get(indexes, cur), Dict.get(indexes, symbol)) {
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
		|> tupleFirst

main! = |_| {
	Stdout.line!("Part 1: ${distance |> Str.inspect}")
}
