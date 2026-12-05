#include <print>
#include <string>
#include <utils/cli.h>
#include <utils/parsing.h>
#include <vector>

using Input = std::vector<std::string>;

long solve1(const Input &input) {
  auto n = input.size();
  auto m = input[0].length();
  auto trees = 0ul;
  for (auto i = 0u; i < n; i++) {
    for (auto j = 0u; j < m; j++) {
      if (input[i][j] == '#') {
        for (int l = 1; i + l < n && j + l < m; l++) {
          if (input[i + l][j] == '#' && input[i][j + l] == '#' &&
              input[i + l][j + l] == '#') {
            trees++;
          }
        }
      }
    }
  }

  return trees;
}

long solve2(const Input &input) {
  int n = input.size();
  int m = input[0].length();
  auto trees = 0ul;
  for (auto x = 0; x < n; x++) {
    for (auto y = 0; y < m; y++) {
      if (input[x][y] == '#') {
        for (auto dx = 1; x + dx < n; dx++) {
          for (auto dy = 0; y + dy < m; dy++) {
            auto p2x = x + dx;
            auto p2y = y + dy;

            auto p3x = x - dy;
            auto p3y = y + dx;

            auto p4x = x - dy + dx;
            auto p4y = y + dx + dy;

            if (p2x >= 0 && p2y >= 0 && p3x >= 0 && p3y >= 0 && p4x >= 0 &&
                p4y >= 0 && p2x < n && p3x < n && p4x < n && p2y < m &&
                p3y < m && p4y < m && input[p2x][p2y] == '#' &&
                input[p3x][p3y] == '#' && input[p4x][p4y] == '#') {
              trees++;
            }
          }
        }
      }
    }
  }

  return trees;
}

int main(int argc, char *argv[]) {
  return CLIWrapper{argc, argv, 3}.run(
      [](CLIArguments &args, std::vector<std::string> lines) {
        if (args.runPart1()) {
          std::println("Part1:\n{}", solve1(lines));
        }
        if (args.runPart2()) {
          std::println("Part2:\n{}", solve2(lines));
        }
      });
}
