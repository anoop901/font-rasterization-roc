import Geometry.Vector

subdivision_limit = 0.5

ContourProcessing :: {}.{
	Segment := [
		StraightSegment(Vector(F64), Vector(F64)),
		CurvedSegment(Vector(F64), Vector(F64), Vector(F64)),
	].{
		is_eq : Segment, Segment -> Bool
		is_eq = |s1, s2| {
			match (s1, s2) {
				(StraightSegment(s1v1, s1v2), StraightSegment(s2v1, s2v2)) => s1v1 == s2v1 and s1v2 == s2v2
				(CurvedSegment(s1v1, s1v2, s1v3), CurvedSegment(s2v1, s2v2, s2v3)) => s1v1 == s2v1 and s1v2 == s2v2 and s1v3 == s2v3
				_ => False
			}
		}
	}

	split_into_contours : List(a), List(U64) -> List(List(a))
	split_into_contours = |list, end_pts_of_contours| {
		var $last = 0
		var $result = []
		for end_pt in end_pts_of_contours {
			len = end_pt + 1 - $last
			$result = $result.append(list.sublist({ start: $last, len }))
			$last = end_pt + 1
		}
		$result
	}

	contour_to_segments : List({ on_curve : Bool, position : Vector(F64) }) -> List(Segment)
	contour_to_segments = |contour| {
		contour_with_imp = insert_implicit_on_curve_points(contour)
		contour_with_imp_rot1 = rot(contour_with_imp, 1)
		contour_with_imp_rot2 = rot(contour_with_imp, 2)
		List.map3(contour_with_imp, contour_with_imp_rot1, contour_with_imp_rot2, |p1, p2, p3| (p1, p2, p3)).join_map(
			|(p1, p2, p3)| {
				if p1.on_curve {
					if p2.on_curve {
						[StraightSegment(p1.position, p2.position)]
					} else {
						[CurvedSegment(p1.position, p2.position, p3.position)]
					}
				} else {
					[]
				}
			},
		)
	}

	expect contour_to_segments([]) == []

	expect contour_to_segments([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		StraightSegment({ x: 10, y: 10 }, { x: 20, y: 50 }),
		StraightSegment({ x: 20, y: 50 }, { x: 30, y: 50 }),
		StraightSegment({ x: 30, y: 50 }, { x: 40, y: 10 }),
		StraightSegment({ x: 40, y: 10 }, { x: 10, y: 10 }),
	]

	expect contour_to_segments([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		CurvedSegment({ x: 10, y: 10 }, { x: 20, y: 50 }, { x: 30, y: 50 }),
		StraightSegment({ x: 30, y: 50 }, { x: 40, y: 10 }),
		StraightSegment({ x: 40, y: 10 }, { x: 10, y: 10 }),
	]

	expect contour_to_segments([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		CurvedSegment({ x: 10, y: 10 }, { x: 20, y: 50 }, { x: 25, y: 50 }),
		CurvedSegment({ x: 25, y: 50 }, { x: 30, y: 50 }, { x: 40, y: 10 }),
		StraightSegment({ x: 40, y: 10 }, { x: 10, y: 10 }),
	]

	expect contour_to_segments([
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
	]) == [
		StraightSegment({ x: 20, y: 50 }, { x: 30, y: 50 }),
		CurvedSegment({ x: 30, y: 50 }, { x: 40, y: 10 }, { x: 25, y: 10 }),
		CurvedSegment({ x: 25, y: 10 }, { x: 10, y: 10 }, { x: 20, y: 50 }),
	]

	expect contour_to_segments([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 60 } },
		{ on_curve: False, position: { x: 40, y: 50 } },
		{ on_curve: True, position: { x: 50, y: 10 } },
	]) == [
		CurvedSegment({ x: 10, y: 10 }, { x: 20, y: 50 }, { x: 25, y: 55 }),
		CurvedSegment({ x: 25, y: 55 }, { x: 30, y: 60 }, { x: 35, y: 55 }),
		CurvedSegment({ x: 35, y: 55 }, { x: 40, y: 50 }, { x: 50, y: 10 }),
		StraightSegment({ x: 50, y: 10 }, { x: 10, y: 10 }),
	]

	expect contour_to_segments([
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
	]) == [
		CurvedSegment({ x: 15, y: 30 }, { x: 20, y: 50 }, { x: 25, y: 50 }),
		CurvedSegment({ x: 25, y: 50 }, { x: 30, y: 50 }, { x: 35, y: 30 }),
		CurvedSegment({ x: 35, y: 30 }, { x: 40, y: 10 }, { x: 25, y: 10 }),
		CurvedSegment({ x: 25, y: 10 }, { x: 10, y: 10 }, { x: 15, y: 30 }),
	]

	insert_implicit_on_curve_points : List({ on_curve : Bool, position : Vector(F64) }) -> List({ on_curve : Bool, position : Vector(F64) })
	insert_implicit_on_curve_points = |points| {
		var $result = []
		points_rot1 = rot(points, 1)
		for (p1, p2) in List.map2(points, points_rot1, |p1, p2| (p1, p2)) {
			$result = $result.append(p1)
			if !p1.on_curve and !p2.on_curve {
				$result = $result.append({
					on_curve: True,
					position: Vector.midpoint(p1.position, p2.position),
				})
			}
		}
		$result
	}

	expect insert_implicit_on_curve_points([]) == []

	expect insert_implicit_on_curve_points([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]

	expect insert_implicit_on_curve_points([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]

	expect insert_implicit_on_curve_points([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]) == [
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 25, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 40, y: 10 } },
	]

	expect insert_implicit_on_curve_points([
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
	]) == [
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 30, y: 50 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
		{ on_curve: True, position: { x: 25, y: 10 } },
	]

	expect insert_implicit_on_curve_points([
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 60 } },
		{ on_curve: False, position: { x: 40, y: 50 } },
		{ on_curve: True, position: { x: 50, y: 10 } },
	]) == [
		{ on_curve: True, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 25, y: 55 } },
		{ on_curve: False, position: { x: 30, y: 60 } },
		{ on_curve: True, position: { x: 35, y: 55 } },
		{ on_curve: False, position: { x: 40, y: 50 } },
		{ on_curve: True, position: { x: 50, y: 10 } },
	]

	expect insert_implicit_on_curve_points([
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
	]) == [
		{ on_curve: False, position: { x: 10, y: 10 } },
		{ on_curve: True, position: { x: 15, y: 30 } },
		{ on_curve: False, position: { x: 20, y: 50 } },
		{ on_curve: True, position: { x: 25, y: 50 } },
		{ on_curve: False, position: { x: 30, y: 50 } },
		{ on_curve: True, position: { x: 35, y: 30 } },
		{ on_curve: False, position: { x: 40, y: 10 } },
		{ on_curve: True, position: { x: 25, y: 10 } },
	]

	rot : List(a), U64 -> List(a)
	rot = |l, n| {
		if l.len() == 0 {
			return l
		}
		n_mod = n % l.len()
		List.concat(l.drop_first(n_mod), l.take_first(n_mod))
	}

	recursively_subdivide_segment : Segment -> List(Segment)
	recursively_subdivide_segment = |segment| {
		match segment {
			StraightSegment(_, _) => [segment]
			CurvedSegment(v1, v2, v3) => {
				if Vector.distance(v1, v2) <= subdivision_limit {
					return [segment]
				}
				mid12 = Vector.midpoint(v1, v2)
				mid23 = Vector.midpoint(v2, v3)
				mid = Vector.midpoint(mid12, mid23)
				[
					CurvedSegment(v1, mid12, mid),
					CurvedSegment(mid, mid23, v3),
				].join_map(recursively_subdivide_segment)
			}
		}
	}
}
