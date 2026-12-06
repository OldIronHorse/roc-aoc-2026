import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day02 := {}.{
    run! = || {
        match File.open_reader!("day02.txt")?
            .lines()
            .take_first(1)
            .collect!() {
                [Ok(p)] => {
                    prog = (program).parse_str(p)?
                    d = prog |> distance_for()?
                    _ = Stdout.line!("Day 02, part 1: ${d.to_str()}")?
                    max_d = prog |> maximise() |> distance_for()?
                    Stdout.line!("Day 02, part 2: ${max_d.to_str()}")
                }
                e => Err(BadFile(e))
        }
    }
}

Waypoint := [Red, Orange, Yellow, Green, Blue, Violet].{
    steps_to : Waypoint, Waypoint -> Try(U64, _)
    steps_to = |from, to|
        match (to.to_i64() - from.to_i64()) {
            d if d > 0 => d.to_u64_try()
            d => (d + 6).to_u64_try()
        }

    to_i64 : Waypoint -> I64
    to_i64 = |w|
        match w {
            Red => 0
            Orange => 1
            Yellow => 2
            Green => 3
            Blue => 4
            Violet => 5
        }

    is_eq = |this, that|
        match (this, that) {
            (Red, Red)|(Orange, Orange)|(Yellow, Yellow)|(Green, Green)|(Blue, Blue)|(Violet, Violet) =>
                True
            _ => False
        }
}

distance_for : List(Waypoint) -> Try(U64, _)
distance_for = |prog|
    prog.fold_try(
        { wp: Red, dist: 0},
        |{ wp, dist }, nwp|
            { wp: nwp, dist: dist + wp.steps_to(nwp)? } |> Ok
    ).map_ok(|r| r.dist)

waypoint = Parser.one_of([
    Parser.const(Red).skip(Parser.Utf8.codeunit('r')),
    Parser.const(Orange).skip(Parser.Utf8.codeunit('o')),
    Parser.const(Yellow).skip(Parser.Utf8.codeunit('y')),
    Parser.const(Green).skip(Parser.Utf8.codeunit('g')),
    Parser.const(Blue).skip(Parser.Utf8.codeunit('b')),
    Parser.const(Violet).skip(Parser.Utf8.codeunit('v')),
])

program = Parser.many(waypoint)

Counts := {
    red: U64 ?? 0,
    orange: U64 ?? 0,
    yellow: U64 ?? 0,
    green: U64 ?? 0,
    blue: U64 ?? 0,
    violet: U64 ?? 0,
}. {
    from_program = |prog|
        prog.fold(
            Counts.{},
            |cs, wp|
                match wp {
                    Red => { ..cs, red: cs.red + 1 }
                    Orange => { ..cs, orange: cs.orange + 1 }
                    Yellow => { ..cs, yellow: cs.yellow + 1 }
                    Green => { ..cs, green: cs.green + 1 }
                    Blue => { ..cs, blue: cs.blue + 1 }
                    Violet => { ..cs, violet: cs.violet + 1 }
                }
        )

    best_for = |counts, from|
        match from {
            Red => counts.take_first_from([Red, Violet, Blue, Green, Yellow, Orange])
            Orange => counts.take_first_from([Orange, Red, Violet, Blue, Green, Yellow])
            Yellow => counts.take_first_from([Yellow, Orange, Red, Violet, Blue, Green])
            Green => counts.take_first_from([Green, Yellow, Orange, Red, Violet, Blue])
            Blue => counts.take_first_from([Blue, Green, Yellow, Orange, Red, Violet])
            Violet => counts.take_first_from([Violet, Blue, Green, Yellow, Orange, Red])
        }

    for_waypoint : Counts, Waypoint -> U64
    for_waypoint = |cs, wp|
        match wp {
            Red => cs.red
            Orange => cs.orange
            Yellow => cs.yellow
            Green => cs.green
            Blue => cs.blue
            Violet => cs.violet
        }

    take_first_from : Counts, List(Waypoint) -> Try({ counts: Counts, waypoint: Waypoint }, _)
    take_first_from = |counts, preferences|
        match preferences.find_first(|wp| counts.for_waypoint(wp) > 0) {
            Err(NotFound) => Err(Empty)
            Ok(Red) => { counts: { ..counts, red: counts.red - 1 }, waypoint: Red } |> Ok
            Ok(Orange) => { counts: { ..counts, orange: counts.orange - 1 }, waypoint: Orange } |> Ok
            Ok(Yellow) => { counts: { ..counts, yellow: counts.yellow - 1 }, waypoint: Yellow } |> Ok
            Ok(Green) => { counts: { ..counts, green: counts.green - 1 }, waypoint: Green } |> Ok
            Ok(Blue) => { counts: { ..counts, blue: counts.blue - 1 }, waypoint: Blue } |> Ok
            Ok(Violet) => { counts: { ..counts, violet: counts.violet - 1 }, waypoint: Violet } |> Ok
        }

    is_eq = |this, that|
        this.red == that.red
            and this.orange == that.orange
            and this.yellow == that.yellow
            and this.green == that.green
            and this.blue == that.blue
            and this.violet == that.violet
}

maximise = |prog| {
    do = |cs, prog_max|
        match prog_max {
            [.., wp] =>
                match cs.best_for(wp) {
                    Err(Empty) => prog_max
                    Ok({counts, waypoint: wp1}) => do(counts, prog_max.append(wp1))
                }
            [] => crash "unreachable"
        }

    do(Counts.from_program(prog), [Red]).drop_first(1)
}


# tests

expect {
    Assert.equal(
        32,
        [Red, Yellow, Blue, Red, Yellow, Blue]
            |> maximise()
            |> distance_for()?
    )
}
expect {
    Assert.equal(
        33,
        [Violet, Red, Violet, Blue, Violet, Green]
            |> maximise()
            |> distance_for()?
    )
}

expect Assert.equal(
    [Red, Violet, Orange, Blue, Yellow, Green],
    (program).parse_str("rvobyg")?
)

expect Assert.equal(1, Red |> Waypoint.steps_to(Orange)?)
expect Assert.equal(5, Red |> Waypoint.steps_to(Violet)?)
expect Assert.equal(6, Red |> Waypoint.steps_to(Red)?)
expect Assert.equal(4, Green |> Waypoint.steps_to(Orange)?)

expect Assert.equal(
    16,
    distance_for([Orange, Blue, Blue, Violet, Blue])?
)
expect Assert.equal(
    11,
    distance_for([Red, Orange, Yellow, Green, Blue, Violet])?
)
expect Assert.equal(
    30,
    distance_for([Violet, Blue, Green, Yellow, Orange, Red])?
)
expect Assert.equal(
    35,
    distance_for([Violet, Violet, Violet, Violet, Violet, Violet])?
)

expect Assert.equal(Red, (waypoint).parse_str("r")?)
expect Assert.equal(Yellow, (waypoint).parse_str("y")?)

expect Assert.equal(
    Counts.{ red: 2, yellow: 3, blue: 2 },
    Counts.from_program([Red, Yellow, Blue, Red, Yellow, Blue, Yellow])
)

expect Assert.equal(
    Err(Empty),
    Counts.{}.best_for(Red)
)
expect Assert.equal(
    { counts: Counts.{ orange: 2, yellow: 3, green: 4, blue: 5, violet:6 }, waypoint: Red },
    Counts.{ red: 1, orange: 2, yellow: 3, green: 4, blue: 5, violet:6 }.best_for(Red)?
)
expect Assert.equal(
    { counts: Counts.{ orange: 2, yellow: 3, green: 4, blue: 5, violet:5 }, waypoint: Violet },
    Counts.{ orange: 2, yellow: 3, green: 4, blue: 5, violet:6 }.best_for(Red)?
)
expect Assert.equal(
    { counts: Counts.{ red:1, orange: 1, yellow: 3, green: 4, blue: 5, violet:6 }, waypoint: Orange },
    Counts.{ red: 1, orange: 2, yellow: 3, green: 4, blue: 5, violet:6 }.best_for(Orange)?
)
