import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day07 := {}.{
    run! = || {
        locations = File.open_reader!("day07.txt")?
            .lines()
            .collect!()
            .fold_try(
                Locations.empty(),
                |locs, line| {
                    { id, location } = (rule).parse_str(line?)?
                    locs.insert(id, location) |> Ok
                }
            )?
        shovel = locations.get("SHOVEL")?.location(locations)?
        _ = Stdout.line!("Day 07, part 1: ${Str.inspect(shovel)}")?
        dbg locations.get("X")
        x = locations.get("X")?.location(locations)?
        Stdout.line!("Day 07, part 2: ${Str.inspect(x)}")
    }
}

Location := [
    At({ x: I64, y: I64 }),
    From({ dx: I64, dy: I64, loc: Str }),
    Between({ loc1: Str, loc2: Str }),
].{
    location : Location, Locations -> Try({ x: I64, y: I64 }, _)
    location = |l, ls|
        match l {
            At(pos) => Ok(pos)
            From({ loc, dx, dy }) => {
                { x, y } = ls.get(loc)?.location(ls)?
                Ok({ x: x + dx, y: y + dy })
            }
            Between({ loc1, loc2 }) => {
                { x: x1, y: y1 } = ls.get(loc1)?.location(ls)?
                { x: x2, y: y2 } = ls.get(loc2)?.location(ls)?
                Ok({ x: (x1 + x2) / 2, y: (y1 + y2) / 2 })
            }
            #TODO: if the ls.get fails try a reverse lookup
            # i.e. loc1 between loc and loc2
            # or loc1 is +x,-y from loc
        }

    is_eq = |this, that|
        match (this, that) {
            (At(a), At(b)) => a == b
            (From(a), From(b)) => a == b
            (Between(a), Between(b)) => a == b
            _ => False
        }
}

Locations : Dict(Str, Location)

at = Parser.const(|x| |y| At({ x: x.to_i64_wrap(), y: y.to_i64_wrap() }))
    .skip(Parser.Utf8.string("at "))
    .keep(Parser.Utf8.digits({}))
    .skip(Parser.Utf8.codeunit(','))
    .keep(Parser.Utf8.digits({}))

from = Parser.const(|dx| |dy| |loc| From({ dx, dy, loc }))
    .keep(signed_integer)
    .skip(Parser.Utf8.codeunit(','))
    .keep(signed_integer)
    .skip(Parser.Utf8.string(" from "))
    .keep(Parser.Utf8.rest_str({}))

signed_integer : Parser(Parser.Utf8.Bytes, I64, _)
signed_integer = Parser.const(|sign| |value|
    match sign {
        Positive => value.to_i64_wrap()
        Negative => value.to_i64_wrap().negate()
    })
    .keep(sign)
    .keep(Parser.Utf8.digits({}))

sign = Parser.one_of([
    Parser.const(Positive).skip(Parser.Utf8.codeunit('+')),
    Parser.const(Negative).skip(Parser.Utf8.codeunit('-')),
])

between = Parser.const(|loc1| |loc2| Location.Between({ loc1, loc2 }))
    .skip(Parser.Utf8.string("between "))
    .keep(Parser.chomp_until(' ').map(Str.from_utf8_lossy))
    .skip(Parser.Utf8.string(" and "))
    .keep(Parser.Utf8.rest_str({}))

rule = Parser.const(|id| |location| { id, location })
    .keep(Parser.chomp_until(' ').map(Str.from_utf8_lossy))
    .skip(Parser.Utf8.string(" is "))
    .keep(Parser.one_of([at, from, between]))

# tests

expect Assert.equal(
    { x: 10606, y: 13707 },
    Location.At({ x: 10606, y: 13707 }).location(Locations.empty())?
)

expect {
    b = Location.From({ dx: 17, dy: -161, loc: "A" })
    ls = Locations.empty()
        .insert("A", At({ x: 10606, y: 13707 }))
        .insert("B", b)
    Assert.equal(
        { x: 10623, y: 13546 },
        b.location(ls)?
    )
}

expect {
    ls = Locations.empty()
        .insert("A", Location.At({ x: 10606, y: 13707 }))
        .insert("B", From({ dx: 17, dy: -161, loc: "A" }))
        .insert("C", From({ dx: -91, dy: 60, loc: "D" }))
        .insert("E", At({ x: 10379, y: 13888 }))
        .insert("G", From({ dx: 0, dy: 0, loc: "H" }))
        .insert("SHOVEL", Between({ loc1: "F", loc2: "C" }))
        .insert("F", At({ x: 9960, y: 13817 }))
        .insert("D", Between({ loc1: "E", loc2: "B" }))
    Assert.equal(
        { x: 10185, y: 13797 },
        ls.get("SHOVEL")?.location(ls)?
    )
}

expect Assert.equal(
    Location.At({ x: 10606, y: 13707 }),
    (at).parse_str("at 10606,13707")?
)

expect Assert.equal(
    Location.From({ dx: 17, dy: -161, loc: "A" }),
    (from).parse_str("+17,-161 from A")?
)

expect Assert.equal(
    Location.Between({ loc1: "F" loc2: "C" }),
    (between).parse_str("between F and C")?
)

expect Assert.equal(17, (signed_integer).parse_str("+17")?)
expect Assert.equal(-161, (signed_integer).parse_str("-161")?)

expect Assert.equal(
    { id: "A", location: At({ x: 10606, y:13707 }) },
    (rule).parse_str("A is at 10606,13707")?
)
