import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day06 := {}.{
    run! = || {
        wiring = File.open_reader!("day06.txt")?
            .lines()
            .collect!()
            .map_try(|line| (instruction).parse_str(line?))?
            .fold(Dict.empty(), instruct)
        grid = wiring
            |> border()?
            |> grid_from_border()?
            |> infer_internals(internals(wiring))?
        dbg grid.map(|_pos, (id, _)| id)
        (max_row, max_col) = grid.keys().fold(
            (0, 0),
            |(mr, mc), (r, c)| (r.max(mr), c.max(mc))
        )
        dbg { max_row, max_col }
        (mid_id, _) = grid.get((max_row, max_col))?
        Stdout.line!("Day 06, part 1: ${mid_id.to_str()}")
    }
}

instructions = Parser.many(instruction)

instruction = Parser.const(|id| |cxns| { id, connections: Set.from_list(cxns) })
    .keep(Parser.Utf8.digits({}))
    .skip(Parser.Utf8.codeunit('-'))
    .keep(Parser.Utf8.digits({}).sep_by(Parser.Utf8.codeunit(',')))

Instruction : { id: U64, connections: Set(U64) }
Wiring : Dict(U64, Set(U64))
Tile : (U64, Set(U64))
Grid : Dict((I64, I64), Tile)

instruct : Wiring, Instruction -> Wiring
instruct = |wiring, inst|
    inst.connections.fold(
        wiring.update(
            inst.id,
            |value|
                match value {
                    Err(Missing) => Ok(inst.connections)
                    Ok(v) => Ok(v.union(inst.connections))
                }
        ),
        |ws, id|
            ws.update(
                id,
                |value|
                    match value {
                        Err(Missing) => Ok(Set.single(inst.id))
                        Ok(v) => Ok(v.insert(inst.id))
                    }
            )
    )

is_corner : Tile -> Bool
is_corner = |(_id, cxns)| cxns.len() == 2

corners : Wiring -> Wiring
corners = |wiring|
    wiring.keep_if(|(_id, cxns)| cxns.len() == 2)

edges = |wiring|
    wiring.keep_if(|(_id, cxns)| cxns.len() == 3)

internals = |wiring|
    wiring.keep_if(|(_id, cxns)| cxns.len() == 4)

# corners have 2 connections
# edges have 3 connections

border : Wiring -> Try(List(Tile), _)
border = |wiring| {
    do = |ts, bs|
        if ts.is_empty()
            Ok(bs)
        else {
            (_id, neighbours) = bs.last()?
            (nid, nn) = neighbours.to_list()
                .keep_oks(|n| ts.get(n).map_ok(|t| (n, t)))
                .first()?
            do(ts.remove(nid), bs.append((nid, nn)))
        }

    match corners(wiring).to_list().sort_by(|(id, _)| id) {
        [c0, .. as cs] =>
            do(edges(wiring).insert_all(Dict.from_list(cs)), [c0])
        _ => Err(NoCorners)
    }
}

grid_from_border : List(Tile) -> Try(Grid, _)
grid_from_border = |bs| {
    bs.fold_try(
        {
            row: 0, col: 0,
            deltas: [(0, 0), (0, 1), (1, 0), (0, -1), (-1, 0)]
            grid: Grid.empty()
        },
        |state, tile| {
            ds = if is_corner(tile) state.deltas.drop_first(1) else state.deltas
            (dr, dc) = ds.first()?
            { ..state,
                grid: state.grid.insert((state.row, state.col), tile),
                deltas: ds,
                row: state.row + dr,
                col: state.col + dc,
            } |> Ok
        }
    ).map_ok(|s| s.grid)
}

infer_internals : Grid, Wiring -> Try(Grid, _)
infer_internals = |grid, ins| {
    do = |g, ts, row, col|
        if ts.is_empty()
            Ok(g)
        else
            if g.contains((row, col))
                do(g, ts, row + 1, 1)
            else {
                ns = [(-1, 0), (0, -1), (1, 0), (0, 1)]
                    .keep_oks(|(dr, dc)| g.get((row + dr, col + dc)))
                (_, inf) = ns.first()?
                match ns.drop_first(1)
                    .fold(inf, |infr, (_, ms)| infr.intersection(ms))
                    .to_list()
                    .keep_if(|i| ts.contains(i)) {
                        [inferred] =>
                            do(
                                g.insert((row, col), (inferred,ts.get(inferred)?)),
                                ts.remove(inferred),
                                row,
                                col + 1
                            )
                        e => {
                            dbg { e, row, col, ns }
                            Err(NotInferable)
                        }
                }
            }

    do(grid, ins, 1, 1)
}
# tests

expect Assert.equal(
    { id: 7, connections: Set.single(8) },
    (instruction).parse_str("7-8")?
)
expect Assert.equal(
    { id: 6, connections: Set.from_list([9, 8]) },
    (instruction).parse_str("6-9,8")?
)

expect Assert.equal(
    Dict.from_list([
        (7, Set.single(8)),
        (8, Set.from_list([6, 7])),
        (6, Set.from_list([8, 9])),
        (9, Set.single(6)),
    ]),
    [
        { id: 7, connections: Set.single(8) },
        { id: 6, connections: Set.from_list([9, 8]) },
    ].fold(Dict.empty(), instruct)
)

expect Assert.equal(
    Dict.from_list([
        (4, Set.from_list([9, 1])),
        (2, Set.from_list([9, 5])),
        (7, Set.from_list([5, 8])),
        (3, Set.from_list([1, 8])),
    ]),
    [
        "7-8",
        "6-9,8",
        "1-4,6",
        "5-7,6,2",
        "9-2,4",
        "3-1",
        "8-3",
    ].map_try(|line| (instruction).parse_str(line))?
        .fold(Dict.empty(), instruct)
        |> corners()
)

expect Assert.equal(
    Dict.from_list([
        (9, Set.from_list([2, 4, 6])),
        (1, Set.from_list([4, 6, 3])),
        (5, Set.from_list([2, 6, 7])),
        (8, Set.from_list([3, 6, 7])),
    ]),
    [
        "7-8",
        "6-9,8",
        "1-4,6",
        "5-7,6,2",
        "9-2,4",
        "3-1",
        "8-3",
    ].map_try(|line| (instruction).parse_str(line))?
        .fold(Dict.empty(), instruct)
        |> edges()
)
expect Assert.equal(
    [2, 5, 7, 8, 3, 1, 4, 9],
    [
        "7-8",
        "6-9,8",
        "1-4,6",
        "5-7,6,2",
        "9-2,4",
        "3-1",
        "8-3",
    ].map_try(|line| (instruction).parse_str(line))?
        .fold(Dict.empty(), instruct)
        |> border()?
        .map(|(id, _)| id)
)
expect {
    wiring = [
        "7-8",
        "6-9,8",
        "1-4,6",
        "5-7,6,2",
        "9-2,4",
        "3-1",
        "8-3",
    ].map_try(|line| (instruction).parse_str(line))?
        .fold(Dict.empty(), instruct)
    Assert.equal(
        Dict.from_list([
            ((0, 0), 2),
            ((0, 1), 5),
            ((0, 2), 7),
            ((1, 2), 8),
            ((2, 2), 3),
            ((2, 1), 1),
            ((2, 0), 4),
            ((1, 0), 9),
            ((1, 1), 6),
        ]),
        wiring
            |> border()?
            |> grid_from_border()?
            |> infer_internals(internals(wiring))?
            .map(|_pos, (id, _)| id)
    )
}
