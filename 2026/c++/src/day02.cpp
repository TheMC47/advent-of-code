#include <array>
#include <print>
#include <string>
#include <string_view>
#include <utils/cli.h>
#include <utils/parsing.h>
#include <vector>

using Input = std::string;

constexpr std::array<unsigned, 128> charToIdx = []() {
  std::array<unsigned, 128> result{};
  const std::string_view waypoints = "roygbv";

  for (int i = 0; i < 6; i++) {
    result[waypoints[i]] = i;
  }

  return result;
}();

static_assert(charToIdx['g'] == 3, "g is the 4th waypoint");

constexpr std::array<std::array<unsigned, 6>, 6> movements = []() {
  std::array<std::array<unsigned, 6>, 6> result;
  result[0] = {6, 1, 2, 3, 4, 5};
  for (int i = 1; i < 6; i++) {
    for (int j = 0; j < 6; j++) {
      result[i][j] = result[i - 1][((j - 1) + 6) % 6];
    }
  }
  return result;
}();

static_assert(movements[5][5] == 6, "Diagonals loop");

long solve1(const Input &input) {
  const auto waypoints = "roygbv";
  auto totalMoves = 0u;
  auto idx = 0u;

  for (const auto c : input) {
    auto moves = movements[idx][charToIdx[c]];
    totalMoves += moves;
    idx = (idx + moves) % 6;
  }

  return totalMoves;
}

long solve2(const Input &input) {
  std::array<unsigned, 6> occs{};
  for (const auto c : input) {
    occs[charToIdx[c]]++;
  }

  auto totalMoves = occs[0] * 6;

  for (int i = 1; i <= 5; i++) {
    totalMoves += occs[i] == 0 ? -1 : (occs[i] - 1) * 6 + 5;
  }

  return totalMoves;
}

int main(int argc, char *argv[]) {
  return CLIWrapper{argc, argv, 2}.run(
      [](CLIArguments &args, std::vector<std::string> lines) {
        if (args.runPart1()) {
          std::println("Part1:\n{}", solve1(lines[0]));
        }
        if (args.runPart2()) {
          std::println("Part2:\n{}", solve2(lines[0]));
        }
      });
}
