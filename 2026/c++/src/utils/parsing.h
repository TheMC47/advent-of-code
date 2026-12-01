#pragma once
#include <charconv>
#include <format>
#include <stdexcept>
#include <string_view>
#include <system_error>

// Parse the whole of `sv` as a number of type N (int, long, uint64_t, double, ...).
// Throws std::runtime_error on garbage, overflow, or trailing characters.
//   parse<int>("42")      -> 42
//   parse<int>("42abc")   -> throws
//   lines | std::views::transform(parse<long>) | std::ranges::to<std::vector>()
template <typename N> N parse(std::string_view sv) {
  N out{};
  const auto *end = sv.data() + sv.size();
  const auto [ptr, ec] = std::from_chars(sv.data(), end, out);
  if (ec != std::errc()) {
    throw std::runtime_error(std::format("could not parse number from \"{}\": {}",
                                         sv, std::make_error_code(ec).message()));
  }
  if (ptr != end) {
    throw std::runtime_error(
        std::format("trailing characters after number in \"{}\"", sv));
  }
  return out;
}
