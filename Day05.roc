import parser.Parser
import cli.File
import cli.Path
import cli.Stdout
import Assert

Day05 := {}.{
    run! = || {
        # [*7] [*5] [bksp] [1->9] [0->2] [9] [7] [oct] [/2]
        buttons = [
            Times(7), Times(5), Backspace, Swap(1, 9), Swap(0, 2), Number(9),
            Number(7), Octal, Divide(2),
        ]
        ans = accessible_numbers(3, buttons).to_list().sum()
        _ = Stdout.line!("Day 05, part 1: ${ans.to_str()}")?
        ans2 = all_accessible_numbers(buttons).to_list().sum()
        Stdout.line!("Day 05, part 2: ${ans2.to_str()}")
    }
}

Button : [
    Number(U64), Times(U64), Divide(U64), Swap(U64, U64), Octal, Backspace
]

press : U64, Button -> U64
press = |scr, button| {
    res = match button {
        Number(n) => scr * 10 + n
        Times(n) => scr * n
        Divide(n) => scr / n
        Swap(from, to) =>
            scr
                |> to_base_digits(10)
                .fold([], |ds, d| ds.append(if d == from to else d))
                |> from_decimal_digits()
        Octal =>
            scr
                |> to_base_digits(8)
                |> from_decimal_digits()
        Backspace => scr / 10
    }
    if res < 10000
        res
    else
        scr
}

to_base_digits : U64, U64 -> List(U64)
to_base_digits = |number, base| {
    do = |n, ds|
        match (n, ds) {
            (0, []) => [0]
            (0, _) => ds
            _ => do(n / base, ds.prepend(n.mod_by(base)))
        }

    do(number, [])
}

from_decimal_digits = |digits|
    digits.fold(0, |n, d| n * 10 + d)

accessible_numbers : U64, List(Button) -> Set(U64)
accessible_numbers = |presses, buttons| {
    do = |n, ps, numbers| {
        if ps.is_zero()
            numbers.insert(n)
        else
            buttons.fold(
                numbers.insert(n),
                |ns, b| do(press(n, b), ps - 1, ns)
            )
    }

    do(0, presses, Set.single(0))
}

all_accessible_numbers : List(Button) -> Set(U64)
all_accessible_numbers = |buttons| {
    do = |n, numbers|
        if numbers.contains(n)
            numbers
        else
            buttons.fold(numbers.insert(n), |ns, b| do(press(n, b), ns))

    do(0, Set.empty())
}

# tests

expect Assert.equal(9, press(0, Number(9)))
expect Assert.equal(1239, press(123, Number(9)))
expect Assert.equal(246, press(123, Times(2)))
expect Assert.equal(61, press(123, Divide(2)))
expect Assert.equal(1767, press(1969, Swap(9, 7)))
expect Assert.equal(173, press(123, Octal))


expect Assert.equal([1, 2, 3], to_base_digits(123, 10))
expect Assert.equal(123, from_decimal_digits([1, 2, 3]))

expect Assert.equal(
    Set.from_list([0, 9]),
    accessible_numbers(1, [
        Number(9), Times(9), Divide(2), Swap(1, 9), Octal, Backspace,
    ])
)

expect Assert.equal(
    4268,
    accessible_numbers(3, [
        Number(9), Times(9), Divide(2), Swap(1, 9), Octal, Backspace,
    ]).to_list().sum()
)

expect Assert.equal(8192, press(8192, Times(2)))

expect Assert.equal(
    35332647,
    all_accessible_numbers([
        Number(9), Times(9), Divide(2), Swap(1, 9), Octal, Backspace,
    ]).to_list().sum()
)
