BigEndian :: {}.{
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
}
