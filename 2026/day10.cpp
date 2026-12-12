#include "lib.hpp"
#include "main.hpp"
#include "map2d.hpp"
#include "priority.hpp"
#include <cstdint>
#include <iostream>
#include <map>
#include <utility>
#include <vector>

using Maze = Map2D<bool>;

struct Map {
  Maze maze;
  std::vector<Point> starts;
  std::vector<Point> goals;
};

auto parse() {
  auto lines = read_lines();
  auto it = lines.begin();
  std::vector<Map> maps{};
  while (it != lines.end()) {
    std::vector<std::string> sub{};
    while (!it->empty() && it != lines.end()) {
      sub.push_back(*it);
      it++;
    }
    if (it != lines.end())
      it++; // empty line
    if (sub.empty())
      continue;
    std::vector<Point> starts;
    std::vector<Point> goals;
    Maze maze = Maze::from_lines(sub, [&starts, &goals](char c, Point p) {
      switch (c) {
      case '#': return false;
      case '@': starts.push_back(p); break;
      case 'S': goals.push_back(p); break;
      }
      return true;
    });
    maps.push_back(Map{maze, starts, goals});
  }
  return maps;
}

auto dijkstra(const Maze& maze, Point start, Point goal) {
  GreaterPriorityQueue<Point> queue;
  std::map<Point, int> dist;
  std::map<Point, Point> came_from;

  dist.emplace(start, 0);
  queue.emplace(start, 0);

  while (!queue.empty()) {
    auto u = queue.top();
    queue.pop();

    for (auto o : Point::cardinals) {
      auto n = u.id + o;
      if (!maze.get_or(n, false))
        continue;
      auto alt = dist.at(u.id) + 1;
      auto find_n = dist.find(n);
      auto best = find_n == dist.end() ? std::numeric_limits<int64_t>::max() : find_n->second;
      if (alt < best) {
        dist[n] = alt;
        came_from[n] = u.id;
        queue.emplace(n, alt);
      }
    }
  }

  return dist.at(goal);
}

auto all_paths(const Map& map) {
  uint64_t total = 0;
  for (size_t i = 0; i < map.starts.size(); i++) {
    total += dijkstra(map.maze, map.starts.at(i), map.goals.at(i));
  }
  return total;
}

void part1() {
  auto mazes = parse();
  uint64_t total = 1;
  for (auto m : mazes) {
    total *= all_paths(m);
  }
  std::cout << total << "\n";
}

void part2() {}
