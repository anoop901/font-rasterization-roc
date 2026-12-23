Geometry :: {}.{
	lerp : F64, F64, F64 -> F64
	lerp = |x1, x2, t| {
		x1 * (1 - t) + x2 * t
	}

	ilerp : F64, F64, F64 -> F64
	ilerp = |x1, x2, x| {
		(x - x1) / (x2 - x1)
	}

	Vector(a) := { x : a, y : a }.{
		plus : Vector, Vector -> Vector
		plus = |this, other| Vector.{
			x: this.x + other.x,
			y: this.y + other.y,
		}

		times : Vector, a -> Vector where [a.times : a, a -> a]
		times = |this, other| Vector.{
			x: this.x * other,
			y: this.y * other,
		}

		map : Vector(a), (a -> b) -> Vector(b)
		map = |this, f| Vector.{ x: f(this.x), y: f(this.y) }

		vlerp : Vector(F64), Vector(F64), F64 -> Vector(F64)
		vlerp = |v1, v2, t| Vector.{
			x: lerp(v1.x, v2.x, t),
			y: lerp(v1.y, v2.y, t),
		}

		midpoint : Vector(F64), Vector(F64) -> Vector(F64)
		midpoint = |v1, v2| {
			vlerp(v1, v2, 0.5)
		}

		is_eq : _

		minus : Vector, Vector -> Vector
		minus = |v1, v2| Vector.{
			x: v1.x - v2.x,
			y: v1.y - v2.y,
		}

		abs : Vector(F64) -> F64
		abs = |v| (v.x * v.x + v.y * v.y).sqrt()

		distance : Vector(F64), Vector(F64) -> F64
		distance = |v1, v2| (v1 - v2).abs()
	}

	Rectangle(a) := { min : Vector(a), max : Vector(a) }.{
		surrounding : Rectangle, Rectangle -> Rectangle
		surrounding = |rect1, rect2| {
			Rectangle.{ min: { x: rect1.min.x.min(rect2.min.x), y: rect1.min.y.min(rect2.min.y) }, max: { x: rect1.max.x.max(rect2.max.x), y: rect1.max.y.max(rect2.max.y) } }
		}

		is_eq : _

		translate : Rectangle, Vector -> Rectangle
		translate = |rect, v| Rectangle.{
			min: rect.min + v,
			max: rect.max + v,
		}

		dims : Rectangle -> Vector
		dims = |rect| rect.max - rect.min

		contains : Rectangle, Vector -> Bool
		contains = |rect, v|
			rect.min.x <= v.x and v.x < rect.max.x and
				rect.min.y <= v.y and v.y < rect.max.y

	}
}
