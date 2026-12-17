import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert
import Euclid exposing [Vector]

Day06 := {}.{
    run! = || {
        id = File.open_reader!("day06.txt")?
            .lines()
            .collect!()
            .map_try(|line| (light).parse_str(line?))?
            |> normalise()
            |> infer_grid()?
            |> middle()?
        Stdout.line!("Day 06, part 1: ${id.to_str()}")
    }
}

Id : U64
Light : (Id, Set(Id))
Lights : List((Id, Set(Id)))
Pos : Vector(I64)
Grid : Dict(Pos, Id)

normalise : Lights -> Lights
normalise = |lights|
    lights.fold(
        Dict.from_list(lights),
        |ls, (id, ids)|
            ids.fold(
                ls,
                |l, i|
                    l.update(i, |maybe_ns|
                        match maybe_ns {
                            Ok(ns) => ns.insert(id) |> Ok
                            Err(Missing) => Set.single(id) |> Ok
                        }
                    )
            )
    ).to_list().sort_with(|a, b|
        match (a, b) {
            ((_, a_ids), (_, b_ids)) if a_ids.len() < b_ids.len() => Before
            ((_, a_ids), (_, b_ids)) if a_ids.len() > b_ids.len() => After
            ((a_id, _), (b_id, _)) if a_id < b_id => Before
            ((a_id, _), (b_id, _)) if a_id > b_id => After
            _ => Same
        }
    )

corners : Lights -> Lights
corners = |lights|
    lights.keep_if(|(_, ids)| ids.len() == 2)

edges : Lights -> Lights
edges = |lights|
    lights.keep_if(|(_, ids)| ids.len() == 3)

infer_grid : Lights -> Try(Grid, _)
infer_grid = |lights| {
    size = lights.len().to_dec().sqrt().to_i64_wrap()
    List.from_iter((0..<size).iter()).fold_try(
        { grid: Grid.empty(), lights: normalise(lights) },
        |gr, y|
            List.from_iter((0..<size).iter()).fold_try(
                gr,
                |{ grid, lights: ls }, x|
                    match [Pos.{ x: -1, y: 0 }, { x: 0, y: -1 }]
                            .keep_oks(|dpos| grid.get({ x: x.to_i64_wrap(), y: y.to_i64_wrap() } + dpos)) {
                        [] => {
                            (id, _) = corners(ls).first()?
                            {
                                grid: grid.insert({ x: x.to_i64_wrap(), y: y.to_i64_wrap() }, id),
                                lights: ls.drop_if(|(lid, _)| lid == id),
                            } |> Ok
                        }
                        ns => {
                            (id, _) = ls.find_first(
                                    |(_, ids)|
                                        ns.all(|nid| ids.contains(nid))
                                )?
                            {
                                grid: grid.insert({ x, y }, id),
                                lights: ls.drop_if(|(lid, _)| lid == id),
                            } |> Ok
                        }
                    }
            )
    ).map_ok(|gl| gl.grid)
}

light = Parser.const(|id| |ids| (id, Set.from_list(ids)))
    .keep(Parser.Utf8.digits({}))
    .skip(Parser.Utf8.codeunit('-'))
    .keep(Parser.Utf8.digits({}).sep_by(Parser.Utf8.codeunit(',')))

middle : Grid -> Try(Id, _)
middle = |grid|
    grid.get(
        grid.keys()
            .fold(Vector.make(0, 0), |{ x: mx, y: my }, { x, y }| { x: mx.max(x), y: my.max(y) })
            .plus(Vector.make(1, 1))
            .div_by_scalar(2)
    )

# tests

expect Assert.equal(
    [
        (1, Set.single(4)),
        (9, Set.single(4)),
        (4, Set.from_list([1, 9])),
    ],
    normalise([
        (9, Set.single(4)),
        (1, Set.single(4)),
    ])
)

expect Assert.equal(
    [
        (2, Set.from_list([5, 9])),
        (3, Set.from_list([1, 8])),
        (4, Set.from_list([1, 9])),
        (7, Set.from_list([5, 8])),
        (1, Set.from_list([3, 4, 6])),
        (5, Set.from_list([2, 6, 7])),
        (8, Set.from_list([3, 6, 7])),
        (9, Set.from_list([2, 4, 6])),
        (6, Set.from_list([1, 5, 8, 9])),
    ],
    normalise([
        (7, Set.single(8)),
        (6, Set.from_list([9,8])),
        (1, Set.from_list([4,6])),
        (5, Set.from_list([7,6,2])),
        (9, Set.from_list([2,4])),
        (3, Set.single(1)),
        (8, Set.single(3)),
    ])
)

expect Assert.equal((5, Set.from_list([7, 6, 2])), (light).parse_str("5-7,6,2")?)

expect Assert.equal(
    [
        (2, Set.from_list([5, 9])),
        (3, Set.from_list([1, 8])),
        (4, Set.from_list([1, 9])),
        (7, Set.from_list([5, 8])),
    ],
    corners([
        (1, Set.from_list([3, 4, 6])),
        (2, Set.from_list([5, 9])),
        (3, Set.from_list([1, 8])),
        (4, Set.from_list([1, 9])),
        (5, Set.from_list([2, 6, 7])),
        (6, Set.from_list([1, 5, 8, 9])),
        (7, Set.from_list([5, 8])),
        (8, Set.from_list([3, 6, 7])),
        (9, Set.from_list([2, 4, 6])),
    ])
)

expect Assert.equal(
    [
        (1, Set.from_list([3, 4, 6])),
        (5, Set.from_list([2, 6, 7])),
        (8, Set.from_list([3, 6, 7])),
        (9, Set.from_list([2, 4, 6])),
    ],
    edges([
        (1, Set.from_list([3, 4, 6])),
        (2, Set.from_list([5, 9])),
        (3, Set.from_list([1, 8])),
        (4, Set.from_list([1, 9])),
        (5, Set.from_list([2, 6, 7])),
        (6, Set.from_list([1, 5, 8, 9])),
        (7, Set.from_list([5, 8])),
        (8, Set.from_list([3, 6, 7])),
        (9, Set.from_list([2, 4, 6])),
    ])
)

expect Assert.equal(
    Dict.from_list([
        ({ x: 0, y: 0}, 2),
        ({ x: 1, y: 0}, 5),
        ({ x: 2, y: 0}, 7),
        ({ x: 0, y: 1}, 9),
        ({ x: 1, y: 1}, 6),
        ({ x: 2, y: 1}, 8),
        ({ x: 0, y: 2}, 4),
        ({ x: 1, y: 2}, 1),
        ({ x: 2, y: 2}, 3),
    ]),
    infer_grid([
        (1, Set.from_list([3, 4, 6])),
        (2, Set.from_list([5, 9])),
        (3, Set.from_list([1, 8])),
        (4, Set.from_list([1, 9])),
        (5, Set.from_list([2, 6, 7])),
        (6, Set.from_list([1, 5, 8, 9])),
        (7, Set.from_list([5, 8])),
        (8, Set.from_list([3, 6, 7])),
        (9, Set.from_list([2, 4, 6])),
    ])?
)

expect Assert.equal(
    6,
    Dict.from_list([
        ({ x: 0, y: 0}, 2),
        ({ x: 1, y: 0}, 5),
        ({ x: 2, y: 0}, 7),
        ({ x: 0, y: 1}, 9),
        ({ x: 1, y: 1}, 6),
        ({ x: 2, y: 1}, 8),
        ({ x: 0, y: 2}, 4),
        ({ x: 1, y: 2}, 1),
        ({ x: 2, y: 2}, 3),
    ]) |> middle()?
)
