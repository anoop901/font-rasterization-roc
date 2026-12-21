import ContourProcessing exposing [contour_to_segments, recursively_subdivide_segment, split_into_contours]
import FontData
import Geometry exposing [ilerp]
import Geometry.Vector
import Geometry.Rectangle
import Scaler
import Texture

ray_intersection_test : Vector(F64), Vector(F64), Vector(F64) -> I32
ray_intersection_test = |segment_endpoint1, segment_endpoint2, test_point| {
	if segment_endpoint1.y == segment_endpoint2.y {
		# no intersection with horizontal line
		return 0
	}
	t = ilerp(segment_endpoint1.y, segment_endpoint2.y, test_point.y)
	intersection = Vector.vlerp(segment_endpoint1, segment_endpoint2, t)
	if test_point.x >= intersection.x {
		# test point is on the right side of the line containing the segment
		if segment_endpoint1.y < test_point.y and test_point.y <= segment_endpoint2.y {
			# ray from left-infinity to test point intersects upward segment
			return 1
		}
		if segment_endpoint2.y < test_point.y and test_point.y <= segment_endpoint1.y {
			# ray from left-infinity to test point intersects downward segment
			return -1
		}
		0
	} else {
		0
	}
}

aa_subgrid_size = 4

aa_subgrid_offsets =
	(
		(0..<aa_subgrid_size).iter().map(
			|x|
				(0..<aa_subgrid_size).iter().map(
					|y|
						{
							x: (2 * x + 1) / aa_subgrid_size / 2,
							y: (2 * y + 1) / aa_subgrid_size / 2,
						},
				)
					|> List.from_iter,
		)
			|> List.from_iter
	).join_map(|l| l)

calculate_winding_number : Vector, List((Vector, Vector)) -> I32
calculate_winding_number = |test_point, straight_segments|
	straight_segments.map(|segment| ray_intersection_test(segment.0, segment.1, test_point)).sum()

Rasterizer :: {}.{
	rasterize : FontData.Glyph, Scaler -> Try(Texture, [OutOfRange, UnsupportedCompoundGlyph, GlyphNotLongEnough, UnsupportedIdRangeOffset])
	rasterize = |glyph, scaler| {
		x_min = scaler.scale_dist_i16(glyph.x_min).floor_to_i64_try()?
		y_min = scaler.scale_dist_i16(glyph.y_min).floor_to_i64_try()?
		x_max = scaler.scale_dist_i16(glyph.x_max).ceiling_to_i64_try()?
		y_max = scaler.scale_dist_i16(glyph.y_max).ceiling_to_i64_try()?

		bounding_rect = Rectangle.{
			min: { x: x_min, y: y_min },
			max: { x: x_max, y: y_max },
		}

		scaled_points = glyph.points.map(
			|p| {
				on_curve: p.on_curve,
				position: scaler.scale_vector_i16(p.position),
			},
		)

		contours = split_into_contours(scaled_points, glyph.end_pts_of_contours)
		segments = contours.join_map(contour_to_segments)
		subdivided_segments = segments.join_map(recursively_subdivide_segment)
		straight_segments = subdivided_segments.map(
			|segment| {
				match segment {
					StraightSegment(v1, v2) => (v1, v2)
					CurvedSegment(v1, _, v2) => (v1, v2)
				}
			},
		)

		pixels = (y_min..<y_max).iter().map(
			|y_i64|
				(x_min..<x_max).iter().map(
					|x_i64| {
						test_points = aa_subgrid_offsets.map(|offset|
							Vector.{ x: x_i64.to_f64(), y: y_i64.to_f64() } + offset)

						test_points.count_if(|test_point|
							calculate_winding_number(test_point, straight_segments) != 0)
					},
				)
					|> List.from_iter,

		)
			|> List.from_iter

		{ pixels, bounding_rect } |> Ok
	}
}
