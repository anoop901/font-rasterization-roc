import Geometry.Rectangle
import Geometry.Vector

Texture := { pixels : List(List(Bool)), bounding_rect : Rectangle(I64) }.{
	translate : Texture, Vector -> Texture
	translate = |texture, offset| Texture.{
		pixels: texture.pixels,
		bounding_rect: texture.bounding_rect.translate(offset),
	}

	sample : Texture, Vector -> Bool
	sample = |texture, v| {
		offset = v - texture.bounding_rect.min
		offset_x = offset.x.to_u64_try() ?? return False
		offset_y = offset.y.to_u64_try() ?? return False
		(texture.pixels.get(offset_y) ?? return False).get(offset_x) ?? return False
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
							(texture1.bounding_rect.contains(v) and texture1.sample(v)) or
								(texture2.bounding_rect.contains(v) and texture2.sample(v))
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
}
