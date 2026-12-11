import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day08 := {}.{
    run! = || {
        pwd = make_password("bckpswvt", 1227, 16)
        _ = Stdout.line!("Day 08, part 1: ${pwd.to_str()}")?
        pwd2 = make_password("bckpswvt", 1227, 16)
        Stdout.line!("Day 08, part 2: ${pwd2.to_str()}")
    }
}

step : List(U8), U64 -> List(U8)
step = |cs, n|
    cs.concat(cs.drop_first(n - 1).take_first(n).rev())

make_password : Str, U64, U64 -> Str
make_password = |seed, start, length| {
    do = |cs, n|
        if cs.len() >= (start + length)
            cs
        else
            do(cs |> step(n), n + 1)

    do(seed.to_utf8(), 1)
        .drop_first(start - 1)
        .take_first(length)
        |> Str.from_utf8_lossy()
}

expect Assert.equal("abcdea".to_utf8(), "abcde".to_utf8() |> step(1))
expect Assert.equal("abcdeacb".to_utf8(), "abcdea".to_utf8() |> step(2))

expect Assert.equal("dceacbed", make_password("abcde", 60, 8))
#expect Assert.equal("edebcaac", make_password("abcde", 100000000000060, 8))
