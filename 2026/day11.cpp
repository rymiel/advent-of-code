#include "lib.hpp"
#include "main.hpp"
#include <iostream>
#include <sstream>
#include <vector>

enum struct Operation { Add, Sub };

enum struct Condition { None, Gt, Lt };

struct Instruction {
  int64_t a;
  int64_t b;
  Operation op;
  Condition cond;
};

auto parse() {
  auto lines = read_lines();
  auto instructions = std::vector<Instruction>{};
  for (auto line : lines) {
    std::stringstream ss{line};
    Operation op{};
    Condition cond = Condition::None;
    int64_t a{};
    int64_t b{};
    if (line.contains('+')) {
      ss.ignore(100, '+');
      ss >> a;
      op = Operation::Add;
    } else {
      ss.ignore(100, '=');
      ss >> a;
      op = Operation::Sub;
    }

    if (line.contains('>')) {
      ss.ignore(100, '>');
      ss >> b;
      cond = Condition::Gt;
    } else if (line.contains('<')) {
      ss.ignore(100, '<');
      ss >> b;
      cond = Condition::Lt;
    }

    instructions.push_back(Instruction{a, b, op, cond});
  }
  return instructions;
}

void part1() {
  auto instrs = parse();

  int64_t acc = 2026;
  for (auto i : instrs) {

    if (i.cond == Condition::Gt && acc <= i.b)
      continue;
    if (i.cond == Condition::Lt && acc >= i.b)
      continue;
    if (i.op == Operation::Add)
      acc = acc + i.a;
    else
      acc = i.a - acc;
  }
  std::cout << acc << "\n";
}

void part2() {}
