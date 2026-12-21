import FontData
import Geometry.Vector

Scaler :: { scale_factor : F64 }.{
	from : FontData, U64 -> Scaler
	from = |font_data, font_size| Scaler.{
		scale_factor: font_size.to_f64() / font_data.get_units_per_em().to_f64(),
	}

	scale_dist_i16 : Scaler, I16 -> F64
	scale_dist_i16 = |scaler, x| x.to_f64() * scaler.scale_factor

	scale_vector_i16 : Scaler, Vector(I16) -> Vector(F64)
	scale_vector_i16 = |scaler, v| v.map(I16.to_f64).times(scaler.scale_factor)
}
