app [main!] { cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst", roc: "0.1.0" }

import cli.Stdout
import cli.Stderr
import cli.File
import cli.Path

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

	var $counts = Dict.empty()

	for! item in reader.lines() {
		line = item?
		n = U32.from_str(line)?
		$counts = Dict.update(
			$counts,
			n,
			|val| match val {
				Ok(c) => Ok(c + 1)
				Err(Missing) => Ok(1.U32)
			},
		)
	}

	ls = $counts |> Dict.to_list
		|> List.sort_by(|(_, count)| count)

	solution1 = ls
		|> List.take_last(3)
		|> List.fold(1, |total, (val, _)| val * total)
	solution2 = ls
		|> List.take_first(3)
		|> List.fold(1, |total, (val, _)| val * total)

	Ok((solution1, solution2))
}
