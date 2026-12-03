#include "lib.hpp"
#include "main.hpp"
#include "map2d.hpp"
#include <algorithm>
#include <iostream>

auto parse() {
  return Map2D<bool>::from_lines(read_lines(), [](char c) { return c == '#'; });
}

void part1() {
  auto map = parse();
  uint64_t square_count = 0;
  for (auto p : map.points()) {
    if (!map[p])
      continue;

    for (int offset = 1;; offset++) {
      auto corners = std::array{
          p,
          p + Point{offset, 0},
          p + Point{0, offset},
          p + Point{offset, offset},
      };

      if (std::ranges::any_of(corners, [&](Point p) { return !map.in_bounds(p); }))
        break;

      if (std::ranges::all_of(corners, [&](Point p) { return map[p]; }))
        square_count++;
    }
  }

  std::cout << square_count << "\n";
}

void part2() {
  auto map = parse();
  uint64_t square_count = 0;
  for (auto p : map.points()) {
    if (!map[p])
      continue;

    for (int xoffset = 1;; xoffset++) {

      if (p.x + xoffset > map.width) break;

      for (int yoffset = 0;; yoffset++) {
        auto corners = std::array{
            p,
            p + Point{xoffset, yoffset},
            p + Point{xoffset - yoffset, yoffset + xoffset},
            p + Point{-yoffset, xoffset},
        };

        if (std::ranges::any_of(corners, [&](Point p) { return !map.in_bounds(p); }))
          break;

        if (std::ranges::all_of(corners, [&](Point p) { return map[p]; })) {
          square_count++;
        }
      }
    }
  }

  std::cout << square_count << "\n";
}
