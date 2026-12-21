import Geometry.Rectangle
import Geometry.Vector

out_of_bounds_value = 0

Texture := { pixels : List(List(U64)), bounding_rect : Rectangle(I64) }.{
	translate : Texture, Vector -> Texture
	translate = |texture, offset| Texture.{
		pixels: texture.pixels,
		bounding_rect: texture.bounding_rect.translate(offset),
	}

	sample : Texture, Vector -> U64
	sample = |texture, v| {
		offset = v - texture.bounding_rect.min
		offset_x = offset.x.to_u64_try() ?? return out_of_bounds_value
		offset_y = offset.y.to_u64_try() ?? return out_of_bounds_value
		(texture.pixels.get(offset_y) ?? return out_of_bounds_value).get(offset_x) ?? return out_of_bounds_value
	}

	layer : Texture, Texture -> Texture
	layer = |texture1, texture2| {
		new_bounding_rect = Rectangle.surrounding(texture1.bounding_rect, texture2.bounding_rect)
		new_pixels =
			(new_bounding_rect.min.y..<new_bounding_rect.max.y).iter().map(
				|y|
					(new_bounding_rect.min.x..<new_bounding_rect.max.x).iter().map(
						|x| {
							v = Vector.{ x, y }
							sample1 = if texture1.bounding_rect.contains(v) {
								texture1.sample(v)
							} else {
								0
							}
							sample2 = if texture2.bounding_rect.contains(v) {
								texture2.sample(v)
							} else {
								0
							}
							sample1 + sample2
						},
					)
						|> List.from_iter,
			)
				|> List.from_iter
		Texture.{ pixels: new_pixels, bounding_rect: new_bounding_rect }
	}

	layer_all : List(Texture) -> Try(Texture, [ListWasEmpty])
	layer_all = |textures| {
		first_texture = textures.first()?
		textures.drop_first(1).fold(first_texture, layer) |> Ok
	}

	pixels_to_str : Texture -> Str
	pixels_to_str = |texture| {
		texture.pixels.rev().map(
			|pixels_row|
				pixels_row.map(|pixel|
					[" ", ".", ",", ":", ";", "-", "~", "+", "=", "*", "o", "x", "#", "%", "&", "$", "@"].get(pixel) ?? "@")
					|> (|ls| Str.join_with(ls, " ")),
		)
			|> (|lss| Str.join_with(lss, "\n"))
	}
}
