#include <algorithm>
#include <functional>
#include <print>
#include <ranges>
#include <string>
#include <unordered_map>
#include <utils/cli.h>
#include <utils/parsing.h>
#include <vector>

using Input = std::vector<std::pair<long, long>>;

long solve1(const Input &entries) {
  return entries[0].first * entries[1].first * entries[2].first;
}

long solve2(const Input &entries) {
  const auto n = entries.size();

  return entries[n - 1].first * entries[n - 2].first * entries[n - 3].first;
}

int main(int argc, char *argv[]) {
  return CLIWrapper{argc, argv, 1}.run([](CLIArguments &args,
                                          std::vector<std::string> lines) {
    auto nums = lines | std::views::transform(parse<long>) |
                std::ranges::to<std::vector>();

    std::unordered_map<long, long> occ;
    for (auto i : nums) {
      occ[i]++;
    }

    auto entries = occ | std::ranges::to<std::vector<std::pair<long, long>>>();

    std::ranges::sort(entries, std::greater{}, &std::pair<long, long>::second);

    if (args.runPart1()) {
      std::println("Part1:\n{}", solve1(entries));
    }
    if (args.runPart2()) {
      std::println("Part2:\n{}", solve2(entries));
    }
  });
}
