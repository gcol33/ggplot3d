#include <Rcpp.h>
#include <array>
#include <cstdint>
#include <string>

// CRC-32 of the PNG specification (ISO/IEC 15948, annex D): reflected
// polynomial 0xEDB88320, initial value and final xor 0xFFFFFFFF.
// [[Rcpp::export(rng = false)]]
double png_crc32_cpp(Rcpp::RawVector bytes) {
  static const std::array<std::uint32_t, 256> table = [] {
    std::array<std::uint32_t, 256> t{};
    for (std::uint32_t n = 0; n < 256; ++n) {
      std::uint32_t c = n;
      for (int k = 0; k < 8; ++k) c = (c & 1u) ? 0xEDB88320u ^ (c >> 1) : c >> 1;
      t[n] = c;
    }
    return t;
  }();
  std::uint32_t crc = 0xFFFFFFFFu;
  for (R_xlen_t i = 0; i < bytes.size(); ++i) crc = table[(crc ^ bytes[i]) & 0xFFu] ^ (crc >> 8);
  return static_cast<double>(crc ^ 0xFFFFFFFFu);
}

// Standard base64 (RFC 4648, section 4) with padding.
// [[Rcpp::export(rng = false)]]
Rcpp::String base64_encode_cpp(Rcpp::RawVector bytes) {
  static const char alphabet[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
  const std::size_t n = bytes.size();
  std::string out;
  out.reserve((n + 2) / 3 * 4);
  std::size_t i = 0;
  for (; i + 2 < n; i += 3) {
    std::uint32_t v = (std::uint32_t(bytes[i]) << 16) | (std::uint32_t(bytes[i + 1]) << 8) | bytes[i + 2];
    out.push_back(alphabet[v >> 18]); out.push_back(alphabet[(v >> 12) & 63]);
    out.push_back(alphabet[(v >> 6) & 63]); out.push_back(alphabet[v & 63]);
  }
  if (i < n) {
    std::uint32_t v = std::uint32_t(bytes[i]) << 16;
    if (i + 1 < n) v |= std::uint32_t(bytes[i + 1]) << 8;
    out.push_back(alphabet[v >> 18]); out.push_back(alphabet[(v >> 12) & 63]);
    out.push_back(i + 1 < n ? alphabet[(v >> 6) & 63] : '=');
    out.push_back('=');
  }
  return Rcpp::String(out);
}
