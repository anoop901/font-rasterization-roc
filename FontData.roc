import Bytes exposing [i16_from_be_bytes, u16_from_be_bytes, u32_from_be_bytes]
import Geometry.Vector

str_to_tag : Str -> U32
str_to_tag = |s| {
	bytes = s.to_utf8()
	if bytes.len() != 4 {
		crash "tag string must be exactly 4 bytes"
	}
	u32_from_be_bytes(bytes, 0) ?? crash "unreachable"
}

u8_get_bit : U8, U8 -> Bool
u8_get_bit = |byte, bit_idx| (byte.bitwise_and((1.U8).shl_wrap(bit_idx))) != 0

get_table_directory : List(U8) -> Try(Dict(U32, { offset : U64, length : U64 }), [UnexpectedEndOfTableDirectory])
get_table_directory = |font_file_bytes| {
	num_tables = (u16_from_be_bytes(font_file_bytes, 4) ? |_| UnexpectedEndOfTableDirectory).to_u64()
	Bytes.sublist_chunks_try(
		font_file_bytes,
		{
			start: 12,
			chunk_size: 16,
			num_chunks: num_tables,
		},
	)
		.map_err(|_| UnexpectedEndOfTableDirectory)?
		.map(
			|table_directory_entry_bytes| {
				tag = u32_from_be_bytes(table_directory_entry_bytes, 0)
					?? crash "unreachable"
				offset = u32_from_be_bytes(table_directory_entry_bytes, 8)
					?? crash "unreachable"
				length = u32_from_be_bytes(table_directory_entry_bytes, 12)
					?? crash "unreachable"
				(tag, { offset: offset.to_u64(), length: length.to_u64() })
			},
		)
		|> Dict.from_list
		|> Ok
}

parse_glyph : List(U8) -> Try(FontData.Glyph, [UnsupportedCompoundGlyph, GlyphNotLongEnough])
parse_glyph = |glyph_bytes| {
	if glyph_bytes.is_empty() {
		return Ok(FontData.Glyph.{ points: [], end_pts_of_contours: [], num_contours: 0, num_points: 0, x_max: 0, x_min: 0, y_max: 0, y_min: 0 })
	}
	num_contours_i16 = i16_from_be_bytes(glyph_bytes, 0) ? |_| GlyphNotLongEnough
	num_contours = num_contours_i16.to_u64_try() ? |_| UnsupportedCompoundGlyph

	x_min = i16_from_be_bytes(glyph_bytes, 2) ? |_| GlyphNotLongEnough
	y_min = i16_from_be_bytes(glyph_bytes, 4) ? |_| GlyphNotLongEnough
	x_max = i16_from_be_bytes(glyph_bytes, 6) ? |_| GlyphNotLongEnough
	y_max = i16_from_be_bytes(glyph_bytes, 8) ? |_| GlyphNotLongEnough

	end_pts_of_contours_start_glyf_offset = 10
	end_pts_of_contours = Bytes.sublist_chunks_try(
		glyph_bytes,
		{ start: end_pts_of_contours_start_glyf_offset, chunk_size: 2, num_chunks: num_contours },
	)
		.map_err(|_| GlyphNotLongEnough)?
		.map(|chunk| u16_from_be_bytes(chunk, 0) ?? crash "unreachable")
		.map(U16.to_u64)
	end_pts_of_contours_end_glyf_offset = end_pts_of_contours_start_glyf_offset + 2 * num_contours

	num_points = (end_pts_of_contours.last() ?? crash "endPtsOfContour array is empty") + 1
	instruction_length = (u16_from_be_bytes(glyph_bytes, end_pts_of_contours_end_glyf_offset) ? |_| GlyphNotLongEnough).to_u64()

	instructions_start_glyf_offset = end_pts_of_contours_end_glyf_offset + 2
	instructions_end_glyf_offset = instructions_start_glyf_offset + instruction_length

	Flags := {
		on_curve_point : Bool,
		repeat_flag : Bool,
		x_is_same_or_positive_short_vector : Bool,
		x_short_vector : Bool,
		y_is_same_or_positive_short_vector : Bool,
		y_short_vector : Bool,
	}

	flags_start_glyf_offset = instructions_end_glyf_offset
	parse_flags = || {
		var $flags = []
		var $glyf_offset = flags_start_glyf_offset
		while $flags.len() < num_points {
			flags_byte = glyph_bytes.get($glyf_offset) ? |_| GlyphNotLongEnough
			f = Flags.{
				on_curve_point: flags_byte.bitwise_and(0x01) != 0,
				x_short_vector: flags_byte.bitwise_and(0x02) != 0,
				y_short_vector: flags_byte.bitwise_and(0x04) != 0,
				repeat_flag: flags_byte.bitwise_and(0x08) != 0,
				x_is_same_or_positive_short_vector: flags_byte.bitwise_and(0x10) != 0,
				y_is_same_or_positive_short_vector: flags_byte.bitwise_and(0x20) != 0,
			}
			$flags = $flags.append(f)
			$glyf_offset = $glyf_offset + 1
			if f.repeat_flag {
				repeat_count = (glyph_bytes.get($glyf_offset) ? |_| GlyphNotLongEnough).to_u64()
				$flags = $flags.concat(List.repeat(f, repeat_count))
				$glyf_offset = $glyf_offset + 1
			}
		}
		Ok({ flags: $flags, flags_end_glyf_offset: $glyf_offset })
	}

	{ flags, flags_end_glyf_offset } = parse_flags()?

	parse_coordinates : U64, (Flags -> Bool), (Flags -> Bool) -> Try({ coordinates : List(I16), coordinates_end_glyf_offset : U64 }, [GlyphNotLongEnough])
	parse_coordinates = |
		coordinates_start_glyf_offset,
		get_short_vector,
		get_is_same_or_positive_short_vector,
	| {
		var $point_idx = 0
		var $glyf_offset = coordinates_start_glyf_offset
		var $coord = 0
		var $coordinates = []
		for f in flags {
			short_vector = get_short_vector(f)
			coord_delta = if short_vector {
				positive_short_vector = get_is_same_or_positive_short_vector(f)
				abs_coord_delta = (glyph_bytes.get($glyf_offset) ? |_| GlyphNotLongEnough).to_i16()
				$glyf_offset = $glyf_offset + 1
				if positive_short_vector {
					abs_coord_delta
				} else {
					-abs_coord_delta
				}
			} else {
				is_same = get_is_same_or_positive_short_vector(f)
				if is_same {
					0
				} else {
					tmp = i16_from_be_bytes(glyph_bytes, $glyf_offset) ? |_| GlyphNotLongEnough
					$glyf_offset = $glyf_offset + 2
					tmp
				}
			}
			$coord = $coord + coord_delta
			$coordinates = $coordinates.append($coord)
			$point_idx = $point_idx + 1
		}
		Ok({ coordinates: $coordinates, coordinates_end_glyf_offset: $glyf_offset })
	}

	x_coordinates_start_glyf_offset = flags_end_glyf_offset
	{ coordinates: x_coordinates, coordinates_end_glyf_offset: x_coordinates_end_glyf_offset } =
		parse_coordinates(
			x_coordinates_start_glyf_offset,
			|f| f.x_short_vector,
			|f| f.x_is_same_or_positive_short_vector,
		)?

	y_coordinates_start_glyf_offset = x_coordinates_end_glyf_offset
	{ coordinates: y_coordinates, coordinates_end_glyf_offset: _ } =
		parse_coordinates(
			y_coordinates_start_glyf_offset,
			|f| f.y_short_vector,
			|f| f.y_is_same_or_positive_short_vector,
		)?

	points = List.map3(
		flags,
		x_coordinates,
		y_coordinates,
		|f, x, y| {
			on_curve: f.on_curve_point,
			position: { x, y },
		},
	)

	{
		num_contours,
		num_points,
		x_min,
		y_min,
		x_max,
		y_max,
		end_pts_of_contours,
		points,
	}
		|> Ok
}

CmapEncodingRecord := {
	platform_id : U16,
	encoding_id : U16,
	subtable_offset : U64,
}

get_cmap_encoding_records : List(U8) -> Try(List(CmapEncodingRecord), [CmapTableNotLongEnough])
get_cmap_encoding_records = |cmap_table_bytes| {
	num_tables = (u16_from_be_bytes(cmap_table_bytes, 2) ? |_| CmapTableNotLongEnough).to_u64()
	Bytes.sublist_chunks_try(cmap_table_bytes, { start: 4, chunk_size: 8, num_chunks: num_tables })
		.map_err(|_| CmapTableNotLongEnough)?
		.map(
			|encoding_record_bytes| {
				platform_id = u16_from_be_bytes(encoding_record_bytes, 0)
					?? crash "unreachable"
				encoding_id = u16_from_be_bytes(encoding_record_bytes, 2)
					?? crash "unreachable"
				subtable_offset = u32_from_be_bytes(encoding_record_bytes, 4).map_ok(U32.to_u64)
					?? crash "unreachable"
				CmapEncodingRecord.{ platform_id, encoding_id, subtable_offset }
			},
		)
		|> Ok
}

CmapSubtableQuery := {
	platform_id : U16,
	encoding_id : U16,
}

get_cmap_subtable_bytes : List(U8), CmapSubtableQuery -> Try(List(U8), [UnsupportedCmapSubtableFormat(U16), CmapTableNotLongEnough, PlatformEncodingNotFound])
get_cmap_subtable_bytes = |cmap_table_bytes, query| {
	cmap_encoding_records = get_cmap_encoding_records(cmap_table_bytes)?
	cmap_encoding_record = cmap_encoding_records.find_first(|r|
		r.platform_id == query.platform_id and r.encoding_id == query.encoding_id)
		? |_| PlatformEncodingNotFound
	subtable_offset = cmap_encoding_record.subtable_offset
	format = u16_from_be_bytes(cmap_table_bytes, subtable_offset)
		? |_| CmapTableNotLongEnough
	if format != 4 {
		return Err(UnsupportedCmapSubtableFormat(format))
	}
	length = u16_from_be_bytes(cmap_table_bytes, subtable_offset + 2)
		? |_| CmapTableNotLongEnough
	Bytes.sublist_try(cmap_table_bytes, { start: subtable_offset, len: length.to_u64() })
		.map_err(|_| CmapTableNotLongEnough)
}

parse_cmap_subtable : List(U8) -> Try(List(FontData.CmapSegment), [CmapSubtableNotLongEnough])
parse_cmap_subtable = |cmap_subtable_bytes| {
	seg_count_x2 = u16_from_be_bytes(cmap_subtable_bytes, 6) ? |_| CmapSubtableNotLongEnough
	seg_count = (seg_count_x2 / 2).to_u64()

	end_codes_start_offset = 14
	end_codes = Bytes.sublist_chunks_try(cmap_subtable_bytes, { start: end_codes_start_offset, chunk_size: 2, num_chunks: seg_count })
		.map_err(|_| CmapSubtableNotLongEnough)?
		.map(|chunk| u16_from_be_bytes(chunk, 0) ?? crash "unreachable")
	end_codes_end_offset = end_codes_start_offset + 2 * seg_count

	start_codes_start_offset = end_codes_end_offset + 2
	start_codes = Bytes.sublist_chunks_try(cmap_subtable_bytes, { start: start_codes_start_offset, chunk_size: 2, num_chunks: seg_count })
		.map_err(|_| CmapSubtableNotLongEnough)?
		.map(|chunk| u16_from_be_bytes(chunk, 0) ?? crash "unreachable")
	start_codes_end_offset = start_codes_start_offset + 2 * seg_count

	id_deltas_start_offset = start_codes_end_offset
	id_deltas = Bytes.sublist_chunks_try(cmap_subtable_bytes, { start: id_deltas_start_offset, chunk_size: 2, num_chunks: seg_count })
		.map_err(|_| CmapSubtableNotLongEnough)?
		.map(|chunk| i16_from_be_bytes(chunk, 0) ?? crash "unreachable")
	id_deltas_end_offset = id_deltas_start_offset + 2 * seg_count

	id_range_offsets_start_offset = id_deltas_end_offset
	id_range_offsets = Bytes.sublist_chunks_try(cmap_subtable_bytes, { start: id_range_offsets_start_offset, chunk_size: 2, num_chunks: seg_count })
		.map_err(|_| CmapSubtableNotLongEnough)?
		.map(|chunk| u16_from_be_bytes(chunk, 0) ?? crash "unreachable")
	id_range_offsets_end_offset = id_range_offsets_start_offset + 2 * seg_count

	glyph_id_array_start_offset = id_range_offsets_end_offset
	glyph_id_array = cmap_subtable_bytes.drop_first(glyph_id_array_start_offset).chunks_of(2)
		.keep_oks(|chunk| u16_from_be_bytes(chunk, 0))

	List.map4(
		end_codes,
		start_codes,
		id_deltas,
		id_range_offsets,
		|end_code, start_code, id_delta, id_range_offset| {
			{ end_code, start_code, id_delta, id_range_offset }
		},
	).map_with_index(
		|{ end_code, start_code, id_delta, id_range_offset }, seg_index| {
			if id_range_offset == 0 {
				CmapSegment.{ end_code, start_code, mapping: IdDelta(id_delta) }
			} else {
				glyph_id_subarray_start = seg_index + (id_range_offset.to_u64() / 2) - seg_count
				glyph_id_subarray_len = (end_code - start_code + 1) |> U16.to_u64
				glyph_id_subarray = glyph_id_array.sublist({ start: glyph_id_subarray_start, len: glyph_id_subarray_len })
				CmapSegment.{ end_code, start_code, mapping: GlyphIdArray(glyph_id_subarray) }
			}
		},
	)
		|> Ok
}

FontData :: {
	glyph_locations : List(U32),
	glyf_table_bytes : List(U8),
	units_per_em : U16,
	cmap_segments : List(CmapSegment),
	num_glyphs : U64,
	hmetrics : List({ advance_width : U16, lsb : I16 }),
}.{
	Glyph := {
		points : List(Point),
		end_pts_of_contours : List(U64),
		num_contours : U64,
		num_points : U64,
		x_max : I16,
		x_min : I16,
		y_max : I16,
		y_min : I16,
	}.{
		Point := {
			on_curve : Bool,
			position : Vector(I16),
		}
	}
	CmapSegment := {
		start_code : U16,
		end_code : U16,
		mapping : [IdDelta(I16), GlyphIdArray(List(U16))],
	}

	get_glyph : FontData, U64 -> Try(Glyph, [GlyphIndexOutOfBounds, GlyphOutOfBounds, UnsupportedCompoundGlyph, GlyphNotLongEnough])
	get_glyph = |font_data, glyph_index| {
		glyph_start_glyf_offset = font_data.glyph_locations.get(glyph_index) ? |_| GlyphIndexOutOfBounds
		glyph_end_glyf_offset = font_data.glyph_locations.get(glyph_index + 1) ? |_| GlyphIndexOutOfBounds
		glyph_bytes_len = glyph_end_glyf_offset.minus_try(glyph_start_glyf_offset) ? |_| GlyphOutOfBounds
		glyph_bytes = Bytes.sublist_try(
			font_data.glyf_table_bytes,
			{
				start: glyph_start_glyf_offset.to_u64(),
				len: glyph_bytes_len.to_u64(),
			},
		)
			? |_| GlyphOutOfBounds
		parse_glyph(glyph_bytes)
	}

	get_units_per_em : FontData -> U16
	get_units_per_em = |font_data| font_data.units_per_em

	get_advance_width : FontData, U64 -> Try(U16, [GlyphIndexOutOfBounds])
	get_advance_width = |font_data, glyph_index| {
		hmetric = font_data.hmetrics.get(glyph_index)
			? |_| GlyphIndexOutOfBounds
		Ok(hmetric.advance_width)
	}

	char_to_glyph_index : FontData, U16 -> Try(U64, [IdRangeOffsetOutOfBounds])
	char_to_glyph_index = |font_data, char| {
		cmap_segment_try = font_data.cmap_segments.find_first(|cmap_segment| cmap_segment.start_code <= char and char <= cmap_segment.end_code)
		match cmap_segment_try {
			Err(NotFound) => Ok(0)
			Ok(cmap_segment) => {
				match cmap_segment.mapping {
					GlyphIdArray(glyph_id_array) => {
						char_code_offset = char - cmap_segment.start_code
						glyph_id_array.get(char_code_offset.to_u64())
							.map_err(|_| IdRangeOffsetOutOfBounds)
							.map_ok(U16.to_u64)
					}
					IdDelta(delta) => Ok(U16.plus_wrap(char, delta.to_u16_wrap()).to_u64())
				}
			}
		}
	}

	parse = |font_file_bytes| {
		table_directory = get_table_directory(font_file_bytes)?
		get_table_bytes = |tag| {
			tag_u32 = str_to_tag(tag)
			entry = table_directory.get(tag_u32)
				? |_| TableMissing(tag)
			table_bytes = Bytes.sublist_try(font_file_bytes, { start: entry.offset, len: entry.length })
				? |_| TableOutOfBounds(tag)
			Ok(table_bytes)
		}
		head_table_bytes = get_table_bytes("head")?
		units_per_em = u16_from_be_bytes(head_table_bytes, 18) ? |_| HeadTableNotLongEnough
		index_to_loc_format = i16_from_be_bytes(head_table_bytes, 50) ? |_| HeadTableNotLongEnough
		expect index_to_loc_format == 1 # assume long offsets in loca table

		maxp_table_bytes = get_table_bytes("maxp")?
		num_glyphs = (u16_from_be_bytes(maxp_table_bytes, 4) ? |_| MaxpTableNotLongEnough).to_u64()

		loca_table_bytes = get_table_bytes("loca")?
		glyph_locations =
			loca_table_bytes
				.chunks_of(4)
				.map_try(|bytes| u32_from_be_bytes(bytes, 0)) ? |_| LocaTableLengthUnaligned
		expect glyph_locations.len() == num_glyphs + 1

		cmap_table_bytes = get_table_bytes("cmap")?
		cmap_subtable_bytes = get_cmap_subtable_bytes(cmap_table_bytes, { platform_id: 0, encoding_id: 3 })?
		cmap_segments = parse_cmap_subtable(cmap_subtable_bytes)?

		glyf_table_bytes = get_table_bytes("glyf")?

		hhea_table_bytes = get_table_bytes("hhea")?
		num_hmetrics = (u16_from_be_bytes(hhea_table_bytes, 34) ? |_| HheaTableNotLongEnough).to_u64()

		hmtx_table_bytes = get_table_bytes("hmtx")?
		hmetric_bytes_len = 4
		hmetrics1 = Bytes.sublist_chunks_try(
			hmtx_table_bytes,
			{ start: 0, chunk_size: hmetric_bytes_len, num_chunks: num_hmetrics },
		)
			.map_err(|_| HmtxTableNotLongEnough)?
			.map(
				|hmetric_bytes| {
					advance_width: u16_from_be_bytes(hmetric_bytes, 0) ?? crash "unreachable",
					lsb: i16_from_be_bytes(hmetric_bytes, 2) ?? crash "unreachable",
				},
			)

		last_advance_width = (hmetrics1.last() ? |_| HmetricsListWasEmpty).advance_width
		num_left_side_bearings = num_glyphs - num_hmetrics
		left_side_bearings = Bytes.sublist_chunks_try(
			hmtx_table_bytes,
			{ start: hmetric_bytes_len * num_hmetrics, chunk_size: 2, num_chunks: num_left_side_bearings },
		)
			.map_err(|_| HmtxTableNotLongEnough)?
			.map(|left_side_bearing_bytes| i16_from_be_bytes(left_side_bearing_bytes, 0) ?? crash "unreachable")
		hmetrics2 = left_side_bearings.map(|lsb| { advance_width: last_advance_width, lsb })

		hmetrics = List.concat(hmetrics1, hmetrics2)

		FontData.{ glyph_locations, glyf_table_bytes, units_per_em, cmap_segments, num_glyphs, hmetrics } |> Ok
	}
}
