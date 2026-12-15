import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert
import Euclid exposing [Vector]

Day10 := {}.{
    run! = || {
        product = File.open_reader!("day10.txt")?
            .lines()
            .collect!()
            .map_try(|line| line)?
            .split_on("")
            .map(parse)
            .map_try(|{ shelters, paths, starts }|
                starts.to_list()
                    .map_try(|start| find_shelter(shelters, paths, start))?
                    .map(List.len)
                    .sum()
                    |> Ok
            )?.fold(1, U64.times)
        Stdout.line!("Dat 10, part 1: ${product.to_str()}")
    }
}

Pos : Vector(I64)
Paths : Set(Pos)
Shelters : Set(Pos)
Move := [Up, Down, Left, Right].{
    all = [Move.Up, Down, Left, Right]

    from : Move, Pos -> Pos
    from = |move, pos|
        pos + match move {
            Up => Pos.{ x: 0, y: -1 }
            Down => { x: 0, y: 1 }
            Left => { x: -1, y: 0 }
            Right => { x: 1, y: 0 }
        }

    is_eq = |this, that|
        match (this, that) {
            (Up, Up) => True
            (Down, Down) => True
            (Left, Left) => True
            (Right, Right) => True
            _ => False
        }
}

moves_from : Paths, Pos -> List((Move, Pos))
moves_from = |paths, pos|
    Move.all.map(|m| (m, m.from(pos)))
        .keep_if(|(_, p)| paths.contains(p))

find_shelter : Shelters, Paths, Pos -> Try(List(Move), _)
find_shelter = |shelters, paths, start| {
    do : Pos, Set(Pos), List(Move), List(List(Move)) -> List(List(Move))
    do = |pos, breadcrumbs, route, routes| {
        moves = paths |> moves_from(pos)
            .drop_if(|(_, p)| breadcrumbs.contains(p))
        if moves.is_empty()
            routes
        else
            match moves.find_first(|(_, p)| shelters.contains(p)) {
                Ok((m, _)) => routes.append(route.append(m))
                Err(NotFound) =>
                    moves.fold(
                        routes,
                        |rs, (m, p)|
                            do(p, breadcrumbs.insert(pos), route.append(m), rs)
                    )
            }
    }

    do(start, Set.empty(), [], [])
        .sort_by(|route| route.len())
        .first()
        .map_err(|_| NoRouteFound(start))
}

parse : List(Str) -> { shelters: Set(Pos), starts: Set(Pos), paths: Set(Pos) }
parse = |lines|
    lines.fold_with_index(
        { shelters: Set.empty(), starts: Set.empty(), paths: Set.empty() },
        |map, line, y| {
            py = y.to_i64_wrap()
            line.to_utf8()
                .fold_with_index(
                    map,
                    |m, c, x| {
                        px = x.to_i64_wrap()
                        match c {
                            '.' => { ..m,
                                paths: m.paths.insert({ x: px, y: py })
                            }
                            '@' => { ..m,
                                paths: m.paths.insert({ x: px, y: py }),
                                starts: m.starts.insert({ x: px, y: py }),
                            }
                            'S' => { ..m,
                                paths: m.paths.insert({ x: px, y: py }),
                                shelters: m.shelters.insert({ x: px, y: py }),
                            }
                            _ => m
                        }
                    }
                )
        }
    )

# tests

expect Assert.equal({ x: 1, y: 1 }, Move.Up.from(Pos.{ x: 1, y: 2 }))
expect Assert.equal({ x: 1, y: 3 }, Move.Down.from({ x: 1, y: 2 }))
expect Assert.equal({ x: 2, y: 2 }, Move.Right.from({ x: 1, y: 2 }))
expect Assert.equal({ x: 0, y: 2 }, Move.Left.from({ x: 1, y: 2 }))

expect Assert.equal([], moves_from(Paths.empty(), { x: 1, y: 1 }))
expect Assert .equal(
    [(Down, { x: 1, y: 2 })],
    moves_from(
        Set.from_list(
            [{ x: 1, y: 1 }, { x: 1, y: 2 }, { x: 1, y: 3 }, { x: 3, y: 1 }]
        ),
        { x: 1, y: 1 }
    )
)

expect {
    paths = Set.from_list([
        { x: 1, y: 1 }, { x: 3, y: 1 }, { x: 4, y: 1 }, { x: 5, y: 1 },
        { x: 1, y: 2 }, { x: 3, y: 2 }, { x: 5, y: 2},
        { x: 1, y: 3 }, { x: 2, y: 3 }, { x: 3, y: 3 }, { x: 5, y: 3 },
        { x: 1, y: 4 },
        { x: 1, y: 5 }, { x: 2, y: 5 }, { x: 3, y: 5 }, { x: 4, y: 5 },
    ])
    shelters = Set.from_list([{ x: 5, y: 5 }, { x: 11, y: 5 }, { x: 17, y: 5 }])
    Assert.equal(
        [Down, Down, Down, Down, Right, Right, Right, Right],
        find_shelter(shelters, paths.union(shelters), { x: 1, y: 1 })?
    )
}

expect Assert.equal(
    { shelters: Set.empty(), starts: Set.empty(), paths: Set.empty() },
    parse([])
)

expect Assert.equal(
    {
        shelters: Set.single({ x: 1, y: 3 }),
        starts: Set.single({ x: 1, y: 1 }),
        paths: Set.from_list([{ x: 1, y: 1 }, { x: 1, y: 2 }, { x: 1, y: 3 }]),
    },
    parse([
        "##",
        "#@",
        "#.",
        "#S",
    ])
)

expect {
    { shelters, starts, paths } = [
        "###################",
        "#@#...#@....#@....#",
        "#.#.#.#.###.#.#####",
        "#...#.#.#.#.#.#...#",
        "#.#####.#.#.#.#.#.#",
        "#....S#...#S#...#S#",
        "###################",
    ] |> parse()
    product = starts.to_list()
        .map_try(|start| find_shelter(shelters, paths, start))?
        .map(List.len)
        .sum()

    Assert.equal(28, product)
}

expect {
    { shelters, starts, paths } = [
        "#########################",
        "#@..#.#@....#@..#.#@....#",
        "#.###.#.#####.#.#.#####.#",
        "#.....#.#...#.#.#.#.#...#",
        "#####.#.#.###.###.#.#.###",
        "#....S#....S#....S#....S#",
        "#########################",
    ] |> parse()
    product = starts.to_list()
        .map_try(|start| find_shelter(shelters, paths, start))?
        .map(List.len)
        .sum()

    Assert.equal(36, product)
}

expect {
    { shelters, starts, paths } = [
        "#########################",
        "#@..#...#@....#.#@......#",
        "#.#.#.#.#.#####.#.#.#####",
        "#.#...#.#.#.....#.#.....#",
        "#.#######.#.###.#.#####.#",
        "#...#...#.#...#.#.#...#.#",
        "#.#.#.###.###.#.#.###.#.#",
        "#.#....S#.....#S#...#..S#",
        "#########################",
    ] |> parse()
    product = starts.to_list()
        .map_try(|start| find_shelter(shelters, paths, start))?
        .map(List.len)
        .sum()

    Assert.equal(48, product)
}
