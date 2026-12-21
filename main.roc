import "fonts/Georgia.ttf" as font_bytes : List(U8)
import FontData
import Geometry.Vector
import Rasterizer exposing [rasterize]
import Scaler
import Texture

list_list_bool_to_str : List(List(Bool)) -> Str
list_list_bool_to_str = |llb| {
	llb.rev().map(
		|lb| lb.map(
			|b| if b {
				"#"
			} else {
				" "
			},
		)
			|> (|ls| Str.join_with(ls, " ")),
	)
		|> (|lss| Str.join_with(lss, "\n"))
}

rasterize_string : Str, FontData, U64 -> Try(Texture, [ListWasEmpty, UnsupportedIdRangeOffset, GlyphNotLongEnough, UnsupportedCompoundGlyph, OutOfBounds, OutOfRange])
rasterize_string = |str, font_data, font_size| {
	scaler = Scaler.from(font_data, font_size)

	var $current_offset = Vector.{ x: 0, y: 0 }
	var $rasterized_glyphs = []

	for char_byte in str.to_utf8() {
		char = char_byte.to_u16()
		glyph_index = font_data.char_to_glyph_index(char)?
		glyph = font_data.get_glyph(glyph_index)?

		texture = rasterize(glyph, scaler)?.translate($current_offset)

		advance_width = font_data.get_advance_width(glyph_index)?
		scaled_advance_width = scaler.scale_dist_i16(advance_width.to_i16_try()?)
		rounded_advance_width = scaled_advance_width.round_to_i64_try()?

		$rasterized_glyphs = $rasterized_glyphs.append(texture)
		$current_offset = $current_offset + Vector.{ x: rounded_advance_width, y: 0 }
	}

	Texture.layer_all($rasterized_glyphs)
}

main! = |_| {
	font_data = FontData.parse(font_bytes)?
	font_size = 24

	texture = rasterize_string("Hello, world!", font_data, font_size)?
	echo!(list_list_bool_to_str(texture.pixels))
	echo!("\n")

	Ok({})
}
