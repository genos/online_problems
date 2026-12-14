use anyhow::{Context, Error, anyhow, bail};
use std::{fs, str::FromStr};

#[derive(Debug)]
enum Op {
    Add(i64),
    Sub(i64),
}

#[derive(PartialEq, Eq, Debug)]
enum Cond {
    LT(i64),
    GT(i64),
}

#[derive(Debug)]
struct Instruction {
    op: Op,
    cond: Option<Cond>,
}

impl FromStr for Instruction {
    type Err = Error;
    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let tokens = s.split_ascii_whitespace().collect::<Vec<_>>();
        if tokens[..2] != ["acc", "="] {
            bail!("Line doesn't start with 'acc =': {s}");
        }
        let op = match tokens[2..5] {
            ["acc", "+", n] => Op::Add(
                n.parse()
                    .with_context(|| format!("Can't parse {n} as a number"))?,
            ),
            [n, "-", "acc"] => Op::Sub(
                n.parse()
                    .with_context(|| format!("Can't parse {n} as a number"))?,
            ),
            _ => Err(anyhow!("Doesn't match expected ± format"))?,
        };
        let cond = match tokens[5..] {
            ["if", "acc", gl, n] => {
                let i = n
                    .parse()
                    .with_context(|| format!("Can't parse {n} as a number"))?;
                match gl {
                    "<" => Some(Cond::LT(i)),
                    ">" => Some(Cond::GT(i)),
                    _ => Err(anyhow!("Not '<' or '>': {gl}"))?,
                }
            }
            [] => None,
            _ => Err(anyhow!("More tokens at end: {}", tokens[5..].join(" ")))?,
        };
        Ok(Self { op, cond })
    }
}

fn part1(ins: &[Instruction]) -> i64 {
    ins.iter()
        .fold(2026, |acc, Instruction { op, cond }| match cond {
            Some(Cond::LT(n)) if acc >= *n => acc,
            Some(Cond::GT(n)) if acc <= *n => acc,
            _ => match op {
                Op::Add(n) => n + acc,
                Op::Sub(n) => n - acc,
            },
        })
}

// with help from
// https://github.com/LinAGKar/advent-of-code-2026-rust/blob/master/day11/src/main.rs
fn part2(ins: &[Instruction]) -> i64 {
    let mut ys = vec![(2026, 2026)];
    for i in ins.iter().rev() {
        ys = ys
            .into_iter()
            .flat_map(|(y_lo, y_hi)| {
                let mut out = Vec::with_capacity(2);
                let (x_lo, x_hi) = match i.op {
                    Op::Add(n) => (y_lo - n, y_hi - n),
                    Op::Sub(n) => (n - y_hi, n - y_lo),
                };
                match i.cond {
                    Some(Cond::LT(n)) => {
                        if y_hi >= n {
                            out.push((y_lo.max(n), y_hi));
                        }
                        if x_lo < n {
                            out.push((x_lo, x_hi.min(n - 1)));
                        }
                    }
                    Some(Cond::GT(n)) => {
                        if y_lo <= n {
                            out.push((y_lo, y_hi.min(n)));
                        }
                        if x_hi > n {
                            out.push((x_lo.max(n + 1), x_hi))
                        }
                    }
                    None => out.push((x_lo, x_hi)),
                }
                out.into_iter()
            })
            .collect();
        ys.sort_unstable();
        for i in (1..ys.len()).rev() {
            if ys[i - 1].1 + 1 == ys[i].0 {
                ys[i - 1].1 = ys[i].1;
                ys.remove(i);
            }
        }
    }
    ys.into_iter().map(|(lo, hi)| hi - lo + 1).sum()
}

fn main() -> Result<(), Error> {
    let input = fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/", "input.txt"))
        .context("Can't read file")?
        .lines()
        .map(str::parse::<Instruction>)
        .collect::<Result<Vec<Instruction>, Error>>()?;
    println!("{}", part1(&input));
    println!("{:?}", part2(&input));
    Ok(())
}
