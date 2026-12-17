# SPDX-License-Identifier: UPL-1.0
# Copyright (c) 2026 Simon Redding
app [main!] {
    cli: platform "https://github.com/roc-lang/basic-cli/releases/download/0.28.1/7brgwR8YUqfeGrkdfF1V4GPPN7DnP7ftqub9KcrTEZtr.tar.zst",
    parser: "https://github.com/lukewilliamboswell/roc-parser/releases/download/7.0.0/AQYo9jyEyvvZDqbburZzjF2v1H2Ei1PSsipXYeQypWyh.tar.zst",
}

import cli.Stdout
import cli.Stderr
import cli.OsStr
import Day01
import Day02
import Day03
import Day04
import Day05
import Day06
import Day07
import Day08
import Day09
import Day10
import Day11

main! = |args| {
    match args.map_try(OsStr.to_str_try)? {
        ["1"] => Day01.run!()
        ["2"] => Day02.run!()
        ["3"] => Day03.run!()
        ["4"] => Day04.run!()
        ["5"] => Day05.run!()
        ["6"] => Day06.run!()
        ["7"] => Day07.run!()
        ["8"] => Day08.run!()
        ["9"] => Day09.run!()
        ["10"] => Day10.run!()
        ["11"] => Day11.run!()
        a => Stdout.line!("invalid args: ${Str.inspect(a)}")
    }
}
