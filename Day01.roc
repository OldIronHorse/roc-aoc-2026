import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day01 := {}.{
    run! = || {
        ids_by_freq = File.open_reader!("day01.txt")?
            .lines()
            .collect!()
            |> lines_to_numbers()?
            |> count_occurrences()
            .to_list()
            .sort_by(|(_, count)| count)
        top_3_product= ids_by_freq
            .take_last(3)
            .fold(1, |p, (id, _)| id * p)
        _ = Stdout.line!("Day 01, part 1: ${top_3_product.to_str()}")?
        bottom_3_product= ids_by_freq
            .take_first(3)
            .fold(1, |p, (id, _)| id * p)
        Stdout.line!("Day 01, part 2: ${bottom_3_product.to_str()}")
    }
}

lines_to_numbers = |lines| lines.map_try(|line| U64.from_str(line?))
count_occurrences = |ns|
    ns.fold(
        Dict.empty(),
        |counts, id| counts.update(
            id,
            |value|
                match value {
                    Ok(v) => Ok(v + 1)
                    Err(Missing) => Ok(1)
                }
        )
    )


# tests

expect Assert.equal(
    186276,
    [
        Ok("57"),
        Ok("57"),
        Ok("55"),
        Ok("57"),
        Ok("76"),
        Ok("78"),
        Ok("57"),
        Ok("45"),
        Ok("43"),
        Ok("78"),
        Ok("43"),
        Ok("76"),
        Ok("43"),
        Ok("78"),
        Ok("57"),
        Ok("45"),
        Ok("57"),
        Ok("76"),
        Ok("43"),
        Ok("43"),
        Ok("76"),
    ] |> lines_to_numbers()?
        |> count_occurrences()
        .to_list()
        .sort_by(|(_, v)| v)
        .take_last(3)
        .fold(1, |p, (k, _)| p * k)
)

expect Assert.equal(
    [57, 57, 55, 57, 76, 78, 57, 45, 43, 78, 43, 76, 43, 78, 57, 45, 57, 76, 43, 43, 76],
    [
        Ok("57"),
        Ok("57"),
        Ok("55"),
        Ok("57"),
        Ok("76"),
        Ok("78"),
        Ok("57"),
        Ok("45"),
        Ok("43"),
        Ok("78"),
        Ok("43"),
        Ok("76"),
        Ok("43"),
        Ok("78"),
        Ok("57"),
        Ok("45"),
        Ok("57"),
        Ok("76"),
        Ok("43"),
        Ok("43"),
        Ok("76"),
    ] |> lines_to_numbers()?
)
