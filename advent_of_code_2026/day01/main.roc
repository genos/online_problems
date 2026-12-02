app [main!] {
	roc: "0.1.0",
}

import "input.txt" as input : Str

nums = |s| {
	s.split_on("\n").map_try(U64.from_str)
}

sorted_by_count : List(U64) -> List(U64)
sorted_by_count = |xs| {
	xs.fold(
		Dict.empty(),
		|acc, x| acc.update(
			x,
			|v| match v {
				Err(Missing) => Ok(1.U64)
				Ok(n) => Ok(n + 1)
			},
		),
	).to_list().sort_by(|x| x.1).map(|x| x.0)
}

main! = |_args| {
	ns = nums(input).map_ok(sorted_by_count)?
	p1 = ns.take_last(3).fold(1, U64.times)
	p2 = ns.take_first(3).fold(1, U64.times)
	echo!("${Str.inspect(p1)}\n${Str.inspect(p2)}\n")
	Ok({})
}
