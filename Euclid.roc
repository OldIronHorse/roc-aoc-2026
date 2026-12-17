import Assert

Euclid := {}. {
    Vector(a) := { x: a, y: a }.{
        make : a, a -> Vector(a)
        make = |x, y| { x, y }

        rotate_left = |v|
            Vector.make(v.y.negate(), v.x)

        is_eq : Vector(a), Vector(a) -> Bool
            where [ a.is_eq : a, a -> Bool ]
        is_eq = |this, that|
            this.x == that.x and this.y == that.y

        is_lt : Vector(a), Vector(a) -> Bool
            where [ a.is_lt : a, a -> Bool ]
        is_lt = |this, that|
            this.x < that.x and this.y < that.y

        is_gt : Vector(a), Vector(a) -> Bool
            where [ a.is_gt : a, a -> Bool ]
        is_gt = |this, that|
            this.x > that.x and this.y > that.y

        is_lte : Vector(a), Vector(a) -> Bool
            where [ a.is_lte : a, a -> Bool ]
        is_lte = |this, that|
            this.x <= that.x and this.y <= that.y

        is_gte : Vector(a), Vector(a) -> Bool
            where [ a.is_gte : a, a -> Bool ]
        is_gte = |this, that|
            this.x >= that.x and this.y >= that.y

        plus : Vector(a), Vector(a) -> Vector(a)
            where [ a.plus : a, a -> a ]
        plus = |lhs, rhs|
            Vector.{ x: lhs.x + rhs.x, y: lhs.y + rhs.y }

        minus : Vector(a), Vector(a) -> Vector(a)
            where [ a.minus : a, a -> a ]
        minus = |lhs, rhs|
            Vector.{ x: lhs.x - rhs.x, y: lhs.y - rhs.y }

        div_by_scalar : Vector(a), a -> Vector(a)
            where [ a.div_by : a, a -> a ]
        div_by_scalar = |{ x, y }, d|
            Vector.{ x: x / d, y: y / d }

        to_hash = |this, hasher|
            hasher |> this.x.to_hash() |> this.y.to_hash()

        order_relative_to = |this, that|
            if this.x < that.x
                Before
            else if this.x > that.x
                After
            else if this.y < that.y
                Before
            else if this.y > that.y
                After
            else
                Same

    }
    Square(a) := {
        vs : List(Vector(a))
    }.{
        make : Vector(a), Vector(a) -> Square(a)
            where [
                a.plus : a, a -> a,
                a.negate : a -> a,
                a.is_gt : a, a -> Bool,
                a.is_lt : a, a -> Bool,
            ]
        make = |vertex, edge| {
            v0 = vertex
            v1 = v0 + edge
            v2 = v1 + edge.rotate_left()
            v3 = v2 + edge.rotate_left().rotate_left()
            Square.{ vs: [v0, v1, v2, v3].sort() }
        }

        is_eq = |this, that|
            this.vs.map2(that.vs, |a, b| a == b).all(|e| e)

        to_hash = |this, hasher|
            this.vs.fold(hasher, |h, v| v.to_hash(h))

        vertices : Square(a) -> List(Vector(a))
        vertices = |this| this.vs
    }
}

# tests

expect Assert.equal(Vector.{ x: 1, y: 2 }, Vector.make(1, 2))
expect Assert.false(Vector.{ x: 2, y: 2 } == Vector.make(1, 2))
expect Assert.false(Vector.{ x: 1, y: 3 } == Vector.make(1, 2))

expect Assert.true(Vector.make(1, 2) <= Vector.make(5, 5))
expect Assert.true(Vector.make(5, 5) <= Vector.make(5, 5))
expect Assert.false(Vector.make(6, 1) <= Vector.make(5, 5))
expect Assert.false(Vector.make(1, 6) <= Vector.make(5, 5))

expect Assert.equal(
    Vector.make(4, 6),
    Vector.make(1, 2) + Vector.make(3, 4)
)
expect Assert.equal(
    Vector.make(-2, 1),
    Vector.make(1, 5) - Vector.make(3, 4)
)

expect Assert.equal(
    Square.{ vs: [
        Vector.{ x: 0, y: 0 },
        Vector.{ x: 2, y: 1 },
        Vector.{ x: 1, y: 3 },
        Vector.{ x: -1, y: 2},
    ].sort() },
    Square.make(Vector.make(0, 0), Vector.make(2, 1))
)

expect Assert.equal(Vector.make(-1, 2), Vector.make(2, 1).rotate_left())
expect Assert.equal(
    Vector.make(-2, -1),
    Vector.make(2, 1).rotate_left().rotate_left()
)

expect Assert.equal(Vector.make(2, 3), Vector.make(4, 6).div_by_scalar(2))
