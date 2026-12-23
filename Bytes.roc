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

	Reader := List(U8).{

		from : List(U8) -> Reader
		from = |bytes| Reader.(bytes)

		read_bytes : Reader, U64 -> Try({ data : List(U8), reader : Reader }, [OutOfBounds])
		read_bytes = |Reader.(bytes), len| {
			data = bytes.take_first(len)
			if data.len() != len {
				return Err(OutOfBounds)
			}
			reader = Reader.(bytes.drop_first(len))
			Ok({ data, reader })
		}

		read_u32_be : Reader -> Try({ data : U32, reader : Reader }, [OutOfBounds])
		read_u32_be = |reader| {
			{ data: data_bytes, reader: new_reader } = read_bytes(reader, 4)?
			data_u32 = U32.from_le_bytes(data_bytes.rev(), 0) ?? crash "unreachable"
			Ok({ data: data_u32, reader: new_reader })
		}

		expect Reader.from([0x12, 0x34, 0x56, 0x78, 0x90, 0xab]).read_u32_be() == Ok({
			data: 0x12345678,
			reader: Reader.([0x90, 0xab]),
		})
		expect Reader.from([0x12, 0x34, 0x56, 0x78]).read_u32_be() == Ok({
			data: 0x12345678,
			reader: Reader.([]),
		})
		expect Reader.from([0x12, 0x34, 0x56]).read_u32_be() == Err(OutOfBounds)
		expect Reader.from([]).read_u32_be() == Err(OutOfBounds)

		read_u16_be : Reader -> Try({ data : U16, reader : Reader }, [OutOfBounds])
		read_u16_be = |reader| {
			{ data: data_bytes, reader: new_reader } = read_bytes(reader, 2)?
			data_u16 = U16.from_le_bytes(data_bytes.rev(), 0) ?? crash "unreachable"
			Ok({ data: data_u16, reader: new_reader })
		}

		expect Reader.from([0x12, 0x34, 0x56, 0x78, 0x90, 0xab]).read_u16_be() == Ok({
			data: 0x1234,
			reader: Reader.([0x56, 0x78, 0x90, 0xab]),
		})
		expect Reader.from([0x12, 0x34]).read_u16_be() == Ok({
			data: 0x1234,
			reader: Reader.([]),
		})
		expect Reader.from([0x12]).read_u16_be() == Err(OutOfBounds)
		expect Reader.from([]).read_u16_be() == Err(OutOfBounds)

		read_i16_be : Reader -> Try({ data : I16, reader : Reader }, [OutOfBounds])
		read_i16_be = |reader| {
			{ data: data_bytes, reader: new_reader } = read_bytes(reader, 2)?
			data_i16 = I16.from_le_bytes(data_bytes.rev(), 0) ?? crash "unreachable"
			Ok({ data: data_i16, reader: new_reader })
		}

		expect Reader.from([0xff, 0xff, 0x56, 0x78, 0x90, 0xab]).read_i16_be() == Ok({
			data: -1,
			reader: Reader.([0x56, 0x78, 0x90, 0xab]),
		})
		expect Reader.from([0xff, 0xff]).read_i16_be() == Ok({
			data: -1,
			reader: Reader.([]),
		})
		expect Reader.from([0x12]).read_i16_be() == Err(OutOfBounds)
		expect Reader.from([]).read_i16_be() == Err(OutOfBounds)

		is_eq : _
	}
}
