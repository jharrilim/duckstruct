// `exp` of an `f32`, as `exp.rs` has it: for the card and for the processor.
static inline float exp_f32(float x) {
  const float magic = 0x1.8p23f;
  float c = x > 89.0f ? 89.0f : x;
  c = c < -104.0f ? -104.0f : c;
  float t = c * 0x1.715476p0f + magic, n = t - magic;
  float r = (c - n * 0x1.62e4p-1f) - n * 0x1.7f7d1cp-20f;
  float p = 1.0f / 5040;
  p = p * r + 1.0f / 720;
  p = p * r + 1.0f / 120;
  p = p * r + 1.0f / 24;
  p = p * r + 1.0f / 6;
  p = p * r + 0.5f;
  float y = 1.0f + (r + r * r * p);
  union { float f; int i; } bits = {t}, half, other;
  int whole = bits.i - 0x4b400000, h = whole >> 1;
  half.i = (h + 127) << 23;
  other.i = (whole - h + 127) << 23;
  return y * half.f * other.f;
}
