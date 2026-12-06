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
                shortest_for(bc) |> Ok
            )?.sum()
        _ = Stdout.line!("Day 04, part 1:${instructions.to_str()}")
        ins = barcodes.join()
            |> shortest_for()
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

shortest_for : Barcode -> U64
shortest_for = |target| {
    (1..=target.len()).iter()
        |> List.from_iter()
        .fold_until(
            target.len(),
            |tl, chunk_size|
                match target.concat(List.repeat(Any, tl.mod_by(chunk_size)))
                    .chunks_of(chunk_size) {
                        [first, .. as rest] =>
                            match rest.fold_try(
                                    first,
                                    |merged, chunk|
                                        merge(merged, chunk)
                                ) {
                                    Ok(m) => Break(m.len())
                                    _ => Continue(tl)
                                }
                        _ => crash "unreachable"
                }
        )
}

merge : Barcode, Barcode -> Try(Barcode, _)
merge = |base, other| {
    do = |b, o, merged|
        match (b, o) {
            ([], []) => Ok(merged)
            (_, []) => Ok(merged.concat(b))
            ([], _) => Err(MergeeTooLong)
            ([bc, .. as rb], [oc, .. as ro]) if bc == oc =>
                do(rb, ro, merged.append(
                    match (bc, oc) {
                        (Any, Any) => Any
                        (Any, c) => c
                        (c, Any) => c
                        _ => bc
                    }
                ))
            _ => Err(Unmergable)
        }

    do(base, other, [])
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

expect Assert.equal(1, shortest_for([Red, Red, Red]))
expect Assert.equal(
    2,
    shortest_for([Any, Red, Violet])
)
expect Assert.equal(
    3,
    shortest_for([Red, Yellow, Blue, Red, Yellow, Blue, Red, Yellow, Blue])
)
expect Assert.equal(
    5,
    shortest_for([Orange, Any, Any, Violet, Any, Any, Any, Yellow])
)

expect Assert.true(makes([Violet, Red], [Any, Red, Violet]))
