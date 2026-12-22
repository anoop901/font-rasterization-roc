Bytes :: {}.{
	u32_from_be_bytes : List(U8), U64 -> Try(U32, [OutOfBounds])
	u32_from_be_bytes = |bytes, index| {
		slice = bytes.sublist({ start: index, len: 4 })
		U32.from_le_bytes(slice.rev(), 0)
	}

	expect u32_from_be_bytes([0x12, 0x34, 0x56, 0x78], 0) == Ok(0x12345678)
	expect u32_from_be_bytes([0x12, 0x34, 0x56], 0) == Err(OutOfBounds)
	expect u32_from_be_bytes([0x12, 0x34, 0x56, 0x78], 1) == Err(OutOfBounds)

	u16_from_be_bytes : List(U8), U64 -> Try(U16, [OutOfBounds])
	u16_from_be_bytes = |bytes, index| {
		slice = bytes.sublist({ start: index, len: 2 })
		U16.from_le_bytes(slice.rev(), 0)
	}

	i16_from_be_bytes : List(U8), U64 -> Try(I16, [OutOfBounds])
	i16_from_be_bytes = |bytes, index| {
		slice = bytes.sublist({ start: index, len: 2 })
		I16.from_le_bytes(slice.rev(), 0)
	}

	# If Ok(_) is returned,
	# - the returned list is guaranteed to have a length of exactly len
	sublist_try : List(U8), { start : U64, len : U64 } -> Try(List(U8), [OutOfBounds])
	sublist_try = |bytes, { start, len }| {
		sublist = bytes.sublist({ start, len })
		if sublist.len() != len {
			return Err(OutOfBounds)
		}
		Ok(sublist)
	}

	# If Ok(_) is returned,
	# - the outer list is guaranteed to have a length of exactly num_chunks
	# - every inner list is guaranteed to have a length of exactly chunk_size
	sublist_chunks_try : List(U8), { start : U64, chunk_size : U64, num_chunks : U64 } -> Try(List(List(U8)), [OutOfBounds])
	sublist_chunks_try = |bytes, { start, chunk_size, num_chunks }| {
		len = chunk_size * num_chunks
		sublist = sublist_try(bytes, { start, len })?
		sublist.chunks_of(chunk_size) |> Ok
	}

	expect sublist_chunks_try([10, 20, 30, 40, 50, 60, 70, 80, 90], { start: 2, chunk_size: 2, num_chunks: 3 }) == Ok([[30, 40], [50, 60], [70, 80]])
	expect sublist_chunks_try([10, 20, 30, 40, 50, 60, 70, 80, 90], { start: 2, chunk_size: 3, num_chunks: 2 }) == Ok([[30, 40, 50], [60, 70, 80]])
	expect sublist_chunks_try([10, 20, 30, 40, 50, 60, 70, 80, 90], { start: 2, chunk_size: 2, num_chunks: 4 }) == Err(OutOfBounds)
	expect sublist_chunks_try([10, 20, 30, 40, 50, 60, 70, 80, 90], { start: 3, chunk_size: 2, num_chunks: 4 }) == Err(OutOfBounds)
}
