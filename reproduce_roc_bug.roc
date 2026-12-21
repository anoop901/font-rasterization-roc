Flags := {
	flag1 : U64,
	flag2 : U64,
	flag3 : U64,
}

main! = |_| {
	flags_record = {
		flags: [Flags.{ flag1: 100, flag2: 200, flag3: 300 }],
	}
	{ flags } = flags_record
	extract_one_flag = |getter| {
		for f in flags {
			return getter(f)
		}
		0.U64
	}
	x1 = extract_one_flag(|f| f.flag3)
	x2 = extract_one_flag(|f| f.flag3)
	echo!("x1=${x1.to_str()} x2=${x2.to_str()}\n")
	Ok({})
}
