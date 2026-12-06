import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert
import Euclid exposing [Vector, Square]

Day03 := {}.{
    run! = || {
        trees = File.open_reader!("day03.txt")?
            .lines()
            .map(|line| line.ok_or("")) # this smells bad... :(
            |> parse()
            |> Set.from_list()
        max_posn = max(trees)
        squares = count_squares(trees, max_posn)
        #squares = combinations(trees, 4)
        #    .fold(0, |n, ts| if is_square(ts) n + 1 else n)
        _ = Stdout.line!("Day 03, part 1: ${squares.to_str()}")?

        Stdout.line!("Day 03, part 2: ${count_rotated_squares(trees)?.to_str()}")
    }
}

count_rotated_squares = |trees| {
    trees.to_list()
        |> combinations(2)
        .fold_try(
            Set.empty(),
            |sqs, root_side|
                match root_side {
                    [root, side] =>
                        sqs.insert(Square.make(root, side - root))
                            .insert(Square.make(side, root - side))
                            |> Ok
                    _ => Err(BadSquareDefinition(root_side))
                }
        )?.to_list()
        .count_if(|s| s.vertices().all(|v| trees.contains(v)))
        |> Ok
}

make_squares = |root_vertex, initial_side, step, canvas| {
    do = |side, sqs| {
        sq = Square.make(root_vertex, side)
        if sq.vertices().all(|v| v <= canvas)
            do(side + step, sqs.append(sq))
        else
            sqs
    }

    do(initial_side, [])
}

combinations = |list, n|
    match (list, n) {
        (_, 0) => [[]]
        ([], _) => []
        ([x, .. as xs], k) =>
            if k < 0
                []
            else
                xs |> combinations(k - 1)
                    .map(|ys| ys.append(x))
                    .concat(combinations(xs, k))
    }

count_squares : Set(Vector), Vector-> U64
count_squares = |trees, max_posn|
    trees.fold(
        0,
        |square_count, root_vertex|
            make_squares(
                root_vertex,
                Vector.make(1, 0),
                Vector.make(1, 0),
                max_posn
            ).fold(
                square_count,
                |sqs, sq| {
                    if sq.vertices().all(|v| trees.contains(v))
                        sqs + 1
                    else
                        sqs
                }
            )
    )

parse = |lines|
    lines.with_index()
        .fold!(
            [],
            |trees, (r, row)|
                row.to_utf8()
                    .map_with_index(|cell, c| (cell, c))
                    .fold(
                        trees,
                        |ts, (cell, c)|
                            if cell == '#'
                                ts.append(
                                    Vector.make(
                                        c.to_i64_wrap(),
                                        r.to_i64_wrap(),
                                    )
                                )
                            else
                                ts
                    )
        )

max = |vs|
    vs.fold(
        Vector.make(0.I64, 0.I64),
        |m, v| Vector.make(m.x.max(v.x), m.y.max(v.y))
    )

# tests

expect Assert.equal(
    Set.from_list(
        [
            [1, 2],
            [1, 3],
            [1, 4],
            [2, 3],
            [2, 4],
            [3, 4],
        ].map(Set.from_list)
    ),
    [1, 2, 3, 4] |> combinations(2)
        .map(Set.from_list)
        |> Set.from_list()
)

expect Assert.equal(
    1,
    count_squares(
        Set.from_list(
            [
                Vector.make(0, 0),
                Vector.make(4, 0),
                Vector.make(0, 4),
                Vector.make(4, 4),
            ]
        ),
        Vector.make(4, 4)
    )
)
expect Assert.equal(
    Set.from_list(
        [
            Vector.make(0, 0),
            Vector.make(4, 0),
            Vector.make(0, 4),
            Vector.make(4, 4),
        ]
    ),
    parse(
        [
            "#...#",
            ".....",
            ".....",
            ".....",
            "#...#",
        ].iter() |> Stream.from_iter()
    ) |> Set.from_list()
)
expect Assert.equal(
    30,
    parse(
        [
            "#####",
            "#####",
            "#####",
            "#####",
            "#####",
        ].iter() |> Stream.from_iter()
    ) |> Set.from_list() |> count_squares(Vector.make(4, 4))
)

expect Assert.equal(
    Vector.make(4,4),
    parse(
        [
            "#####",
            "#####",
            "#####",
            "#####",
            "#####",
        ].iter() |> Stream.from_iter()
    ) |> max()
)

expect Assert.equal(
    Vector.make(4,5),
    parse(
        [
            "....#",
            ".....",
            ".....",
            ".....",
            ".....",
            "#....",
        ].iter() |> Stream.from_iter()
    ) |> max()
)

expect Assert.equal(
    1,
    parse(
        [
            "#...#",
            ".....",
            ".....",
            ".....",
            "#...#",
        ].iter() |> Stream.from_iter()
    ) |> Set.from_list() |> count_rotated_squares()?
)
