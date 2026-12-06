import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert
import Combinatorics exposing [combinations]

Day04 := {}.{
    run! = || {
        barcodes = File.open_reader!("day04.txt")?
            .lines()
            .collect!()
            .map_try(|line| (barcode).parse_str(line?))?
        instructions = barcodes.map_try(|bc|
                shortest_for(bc)
                    .len()
                    |> Ok
            )?.sum()
        _ = Stdout.line!("Day 04, part 1:${instructions.to_str()}")
        ins = barcodes.join()
            |> shortest_for()
            .len()
        Stdout.line!("Day 04, part 2:${ins.to_str()}")
    }
}

Colour := [Red, Orange, Yellow, Green, Blue, Violet, Any].{
    is_eq : Colour, Colour -> Bool
    is_eq = |this, that|
        match (this, that) {
            (Red, Red)
            | (Orange, Orange)
            | (Yellow, Yellow)
            | (Green, Green)
            | (Blue, Blue)
            | (Violet, Violet)
            | (Any, _)
            | (_, Any) => True
            _ => False
        }
}

Barcode : List(Colour)

print = |bc, length|
    bc
        .repeat(length / bc.len() + 1)
        .join()
        .take_first(length)

shortest_for : Barcode -> Barcode
shortest_for = |target| {
    do = |candidates| {
        if candidates.is_empty()
            crash "no candidates"
        else {
            match candidates.find_first(|c| makes(c, target)) {
                Ok(bc) => bc
                Err(NotFound) => {
                    candidates.keep_if(
                        |cs| cs.len() < target.len()
                            and cs.map2(target, |c, t| t == c).all(|b| b)
                    ).fold(
                        [],
                        |cs, candidate|
                            [Red, Orange, Yellow, Green, Blue, Violet]
                                .fold(
                                    [],
                                    |css, c| css.append(candidate.append(c))
                                ).concat(cs)
                    ) |> do()
                }
            }
        }
    }

    do([[Red], [Orange], [Yellow], [Green], [Blue], [Violet]])
}

makes : Barcode, Barcode -> Bool
makes = |instructions, target| {
    do = |ins, ts|
        match (ins, ts) {
            (_, []) => True
            ([], _) => do(instructions, ts)
            ([i, .. as ri], [t, .. as rt]) if i == t => do(ri, rt)
            _ => False
        }

    do(instructions, target)
}

colour = Parser.one_of([
    Parser.const(Red).skip(Parser.Utf8.codeunit('r')),
    Parser.const(Orange).skip(Parser.Utf8.codeunit('o')),
    Parser.const(Yellow).skip(Parser.Utf8.codeunit('y')),
    Parser.const(Green).skip(Parser.Utf8.codeunit('g')),
    Parser.const(Blue).skip(Parser.Utf8.codeunit('b')),
    Parser.const(Violet).skip(Parser.Utf8.codeunit('v')),
    Parser.const(Any).skip(Parser.Utf8.codeunit('?')),
])

barcode = Parser.one_or_more(colour)

# tests

expect Assert.equal(
    [Red, Any, Green, Blue],
    (barcode).parse_str("r?gb")?
)

expect Assert.equal(Red, (colour).parse_str("r")?)
expect Assert.equal(Orange, (colour).parse_str("o")?)
expect Assert.equal(Yellow, (colour).parse_str("y")?)
expect Assert.equal(Green, (colour).parse_str("g")?)
expect Assert.equal(Blue, (colour).parse_str("b")?)
expect Assert.equal(Violet, (colour).parse_str("v")?)
expect Assert.equal(Any, (colour).parse_str("?")?)

expect Assert.equal(Colour.Red, Red)
expect Assert.equal(Colour.Red, Any)
expect Assert.equal(Colour.Any, Red)
expect Assert.false(Colour.Blue == Red)

expect Assert.equal(
    [Colour.Any, Red, Violet],
    [Green, Red, Violet]
)

expect Assert.equal(
    [Colour.Red, Green, Blue, Red, Green, Blue, Red, Green],
    print([Colour.Red, Green, Blue], 8)
)

expect Assert.equal(
    [Colour.Any, Red, Violet],
    print([Colour.Violet, Red], 3)
)

expect Assert.equal([Red], shortest_for([Red, Red, Red]))
expect Assert.equal(
    [Violet, Red],
    shortest_for([Any, Red, Violet])
)
expect Assert.equal(
    [Red, Yellow, Blue],
    shortest_for([Red, Yellow, Blue, Red, Yellow, Blue, Red, Yellow, Blue])
)
expect Assert.equal(
    5,
    shortest_for([Orange, Any, Any, Violet, Any, Any, Any, Yellow]).len()
)

expect Assert.true(makes([Violet, Red], [Any, Red, Violet]))
