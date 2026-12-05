#include "main.hpp"
#include <deque>
#include <iostream>
#include <numeric>
#include <set>
#include <string>
#include <vector>

enum struct Kind { Num, Mul, Div, Trans, Oct, Bksp };

struct Operation {
  Kind kind;
  int a;
  int b;

  auto apply(uint64_t num) const -> uint64_t {
    switch (kind) {
    case Kind::Num: return num * 10 + a;
    case Kind::Mul: return num * a;
    case Kind::Div: return num / a;
    case Kind::Trans: {
      auto s = std::to_string(num);
      char from = std::to_string(a)[0];
      char to = std::to_string(b)[0];
      for (auto& c : s)
        if (c == from)
          c = to;
      return std::stoull(s);
    }
    case Kind::Oct: {
      const size_t buf_size = 20;
      char buf[buf_size]{};
      std::to_chars_result result = std::to_chars(buf, buf + buf_size, num, 8);
      std::string s(buf, result.ptr - buf);
      return std::stoull(s);
    }
    case Kind::Bksp: return num / 10;
    }
  }

  auto apply_safe(uint16_t num) const -> uint16_t {
    auto result = apply(num);
    if (result > 9999)
      return num;
    return result;
  }

  auto operator<=>(const Operation& other) const = default;
};

auto parse() {
  std::vector<std::string> strs;
  std::string s;
  while (std::cin >> s)
    strs.push_back(s);

  std::vector<Operation> ops{};
  for (auto x : strs) {
    Operation op;
    if (x == "[oct]")
      op = Operation{.kind = Kind::Oct};
    else if (x == "[bksp]")
      op = Operation{.kind = Kind::Bksp};
    else if (x.size() == 3)
      op = Operation{.kind = Kind::Num, .a = x[1] - '0'};
    else if (x[1] == '*')
      op = Operation{.kind = Kind::Mul, .a = x[2] - '0'};
    else if (x[1] == '/')
      op = Operation{.kind = Kind::Div, .a = x[2] - '0'};
    else
      op = Operation{.kind = Kind::Trans, .a = x[1] - '0', .b = x[4] - '0'};

    ops.push_back(op);
  }

  return ops;
}

template <typename T>
void iterate_permutation(const std::vector<T>& pool, std::size_t k, std::vector<T>& current,
                         std::invocable<std::vector<T>&> auto&& fn) {
  if (current.size() == k) {
    fn(current);
    return;
  }
  for (const auto& item : pool) {
    current.push_back(item);
    iterate_permutation(pool, k, current, fn);
    current.pop_back();
  }
}

void part1() {
  auto ops = parse();
  std::set<uint64_t> seen{};
  seen.insert(0);
  for (int k = 1; k <= 3; k++) {
    std::vector<Operation> buffer;
    iterate_permutation(ops, k, buffer, [&seen](const auto& perm) {
      uint64_t num = 0;
      for (auto& op : perm)
        num = op.apply(num);
      seen.insert(num);
    });
  }

  std::cout << std::reduce(seen.begin(), seen.end(), uint64_t(0)) << "\n";
}

void part2() {
  auto ops = parse();
  std::set<uint16_t> seen{};
  std::deque<uint16_t> queue{};
  seen.insert(0);
  queue.push_back(0);
  while (!queue.empty()) {
    auto current = queue.front();
    queue.pop_front();

    for (auto op : ops) {
      auto next = op.apply_safe(current);
      if (!seen.contains(next)) {
        seen.insert(next);
        queue.push_back(next);
      }
    }
  }

  std::cout << std::reduce(seen.begin(), seen.end(), uint64_t(0)) << "\n";
}
