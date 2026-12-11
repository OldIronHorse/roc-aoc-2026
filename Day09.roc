import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert
import Euclid exposing [Vector]

Day09 := {}.{
    run! = || {
        ms = File.open_reader!("day09.txt")?
            .lines()
            .collect!()
            .map_try(|line| line)?
            |> parse_board()?
            |> infer_all()
            .to_list()
            .map(print_time)
            .sum()
        Stdout.line!("Day 09, part 1: ${ms.to_str()}")
    }
}

Pos : Vector(I64)
Dir : [North, South, East, West]
Tile : [Obstruction, Trace, NS, EW, SE, SW, NE, NW]
Board : Dict(Pos, Tile)

delta_for : Dir -> Pos
delta_for = |dir|
    match dir {
        North => { x: 0, y: -1 }
        South => { x: 0, y: 1 }
        East => { x: 1, y: 0 }
        West => { x: -1, y: 0 }
    }

conns_for : Board, Pos -> Dict(Dir, Tile)
conns_for = |board, pos|
    [North, South, East, West]
        .keep_oks(|dir| (dir, board.get(pos + delta_for(dir))?) |> Ok)
        .keep_if(|dir_tile|
            match dir_tile {
                (_, Trace)
                | (South, NS) | (North, NS)
                | (South, NE) | (West, NE)
                | (South, NW) | (East, NW)
                | (North, SE) | (West, SE)
                | (North, SW) | (East, SW)
                | (East, EW) | (West, EW)
                    => True
                _ => False
            }
        ) |> Dict.from_list()

infer : Dict(Dir, Tile) -> Try(Tile, _)
infer = |conns| {
    match conns.to_list() {
        [(d0, _), (d1, _)] => tile_from_conns(d0, d1) |> Ok
        _ =>
            match conns.keep_if(|(_, tile)| tile != Trace).to_list() {
                [(d0, _), (d1, _)] => tile_from_conns(d0, d1) |> Ok
                _ => Err(NotInferrable)
            }
    }
}

tile_from_conns = |d0, d1|
    match (d0, d1) {
        (North, South) | (South, North) => NS
        (North, West) | (West, North) => NW
        (North, East) | (East, North) => NE
        (West, South) | (South, West) => SW
        (East, South) | (South, East) => SE
        (East, West) | (West, East) => EW
        _ => crash "unreachable"
    }

parse : Str -> Try(List(Tile), _)
parse = |line|
    line.to_utf8()
        .map_try(tile_from_char)

tile_from_char : U8 -> Try(Tile, _)
tile_from_char = |c|
    match c {
        '.' => Ok(Trace)
        '#' => Ok(Obstruction)
        '|' => Ok(NS)
        'F' => Ok(SE)
        '7' => Ok(SW)
        '-' => Ok(EW)
        'J' => Ok(NW)
        'L' => Ok(NE)
        _ => Err(NotATile(c))
    }

parse_board : List(Str) -> Try(Board, [NotATile(U8)])
parse_board = |lines|
    lines.map_try(parse)?
        .fold_with_index(
            Board.empty(),
            |board, row, y|
                row.fold_with_index(
                    board,
                    |b, tile, x|
                        b.insert({ x: x.to_i64_wrap(), y: y.to_i64_wrap() }, tile)
                )
        ) |> Ok

infer_all : Board -> Board
infer_all = |board0| {
    new_state = board0.keep_if(|(_pos, tile)| tile == Trace)
        .keys()
        .fold(
            { have_inferred: False, board: board0 },
            |{ have_inferred, board }, pos|
                match conns_for(board, pos) |> infer() {
                    Ok(tile) =>
                        { have_inferred: True, board: board.insert(pos, tile) }
                    _ =>
                        { have_inferred, board }
                }
        )
    if new_state.have_inferred
        infer_all(new_state.board)
    else
        new_state.board
}

print_time = |({ x, y }, tile)|
    match tile {
        NS => 2
        EW => 3
        SE => 5
        SW => 7
        NE => 11
        NW => 13
        _ => 0
    } * (1 + y + 1000 * x)

# tests

expect Assert.equal(
    Dict.from_list([(East, Trace), (South, Trace)]),
    Board.from_list([
        ({ x: 0, y: 0 }, Trace),
        ({ x: 1, y: 0 }, Trace),
        ({ x: 0, y: 1 }, Trace),
        ({ x: 1, y: 1 }, Trace),
    ]) |> conns_for({ x: 0, y: 0 })
)

expect Assert.equal(SE, infer(Dict.from_list([(East, Trace), (South, Trace)]))?)

expect Assert.equal(
    SW,
    Board.from_list([
        ({ x: 0, y: 0 }, SE),
        ({ x: 1, y: 0 }, Trace),
        ({ x: 2, y: 0 }, Trace),
        ({ x: 0, y: 1 }, Trace),
        ({ x: 1, y: 1 }, Trace),
        ({ x: 2, y: 1 }, Trace),
    ]) |> conns_for({ x: 2, y: 0 })
        |> infer()?
)

expect Assert.equal(
    EW,
    Board.from_list([
        ({ x: 0, y: 0 }, SE),
        ({ x: 1, y: 0 }, Trace),
        ({ x: 2, y: 0 }, SW),
        ({ x: 0, y: 1 }, Trace),
        ({ x: 1, y: 1 }, Trace),
        ({ x: 2, y: 1 }, Trace),
    ]) |> conns_for({ x: 1, y: 0 })
        |> infer()?
)

expect Assert.equal(
    [Trace, Trace, Trace, Obstruction, Trace, Trace],
    parse("...#..")?
)

expect Assert.equal(
    Board.from_list([
        ({ x: 0, y: 0 }, Trace),
        ({ x: 1, y: 0 }, Trace),
        ({ x: 2, y: 0 }, Trace),
        ({ x: 3, y: 0 }, Obstruction),
        ({ x: 4, y: 0 }, Trace),
        ({ x: 5, y: 0 }, Trace),
        ({ x: 0, y: 1 }, Trace),
        ({ x: 1, y: 1 }, Trace),
        ({ x: 2, y: 1 }, Trace),
        ({ x: 3, y: 1 }, Trace),
        ({ x: 4, y: 1 }, Trace),
        ({ x: 5, y: 1 }, Trace),
        ({ x: 0, y: 2 }, SE),
        ({ x: 1, y: 2 }, Trace),
        ({ x: 2, y: 2 }, Trace),
        ({ x: 3, y: 2 }, Trace),
        ({ x: 4, y: 2 }, SE),
        ({ x: 5, y: 2 }, Trace),
        ({ x: 0, y: 3 }, NE),
        ({ x: 1, y: 3 }, Trace),
        ({ x: 2, y: 3 }, Trace),
        ({ x: 3, y: 3 }, SW),
        ({ x: 4, y: 3 }, Trace),
        ({ x: 5, y: 3 }, Trace),
        ({ x: 0, y: 4 }, Trace),
        ({ x: 1, y: 4 }, Trace),
        ({ x: 2, y: 4 }, Trace),
        ({ x: 3, y: 4 }, Trace),
        ({ x: 4, y: 4 }, Trace),
        ({ x: 5, y: 4 }, Trace),
        ({ x: 0, y: 5 }, Trace),
        ({ x: 1, y: 5 }, Trace),
        ({ x: 2, y: 5 }, Trace),
        ({ x: 3, y: 5 }, Obstruction),
        ({ x: 4, y: 5 }, Trace),
        ({ x: 5, y: 5 }, Trace),
    ]),[
        "...#..",
        "......",
        "F...F.",
        "L..7..",
        "......",
        "...#..",
    ] |> parse_board()?
)

expect {
    expected = Board.from_list([
        ({ x: 0, y: 0 }, SE),
        ({ x: 1, y: 0 }, EW),
        ({ x: 2, y: 0 }, SW),
        ({ x: 3, y: 0 }, Obstruction),
        ({ x: 4, y: 0 }, SE),
        ({ x: 5, y: 0 }, SW),
        ({ x: 0, y: 1 }, NE),
        ({ x: 1, y: 1 }, Trace),
        ({ x: 2, y: 1 }, Trace),
        ({ x: 3, y: 1 }, Trace),
        ({ x: 4, y: 1 }, Trace),
        ({ x: 5, y: 1 }, Trace),
        ({ x: 0, y: 2 }, SE),
        ({ x: 1, y: 2 }, Trace),
        ({ x: 2, y: 2 }, Trace),
        ({ x: 3, y: 2 }, NW),
        ({ x: 4, y: 2 }, SE),
        ({ x: 5, y: 2 }, Trace),
        ({ x: 0, y: 3 }, NE),
        ({ x: 1, y: 3 }, Trace),
        ({ x: 2, y: 3 }, Trace),
        ({ x: 3, y: 3 }, SW),
        ({ x: 4, y: 3 }, Trace),
        ({ x: 5, y: 3 }, Trace),
        ({ x: 0, y: 4 }, SE),
        ({ x: 1, y: 4 }, Trace),
        ({ x: 2, y: 4 }, Trace),
        ({ x: 3, y: 4 }, Trace),
        ({ x: 4, y: 4 }, Trace),
        ({ x: 5, y: 4 }, Trace),
        ({ x: 0, y: 5 }, NE),
        ({ x: 1, y: 5 }, EW),
        ({ x: 2, y: 5 }, NW),
        ({ x: 3, y: 5 }, Obstruction),
        ({ x: 4, y: 5 }, NE),
        ({ x: 5, y: 5 }, NW),
    ])
    actual = [
        "...#..",
        "......",
        "F...F.",
        "L..7..",
        "......",
        "...#..",
    ] |> parse_board()?
        |> infer_all()
    Assert.equal(expected, actual)
}

expect Assert.equal(2, print_time(({ x: 0, y: 0 }, NS)))
expect Assert.equal(3 * (1 + 2 + 1000), print_time(({ x: 1, y: 2 }, EW)))

expect Assert.equal(
    50104,
    [
        "F-7",
        "|#|",
        "L-J",
    ] |> parse_board()?
        .to_list()
        .map(print_time)
        .sum()
)
