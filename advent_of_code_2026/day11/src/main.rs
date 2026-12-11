use anyhow::{Context, Error, anyhow, bail};
use rayon::prelude::*;
use std::{fs, str::FromStr};

#[derive(Debug)]
enum Op {
    Add(i64),
    Sub(i64),
}

impl Op {
    fn apply(&self, x: i64) -> i64 {
        match self {
            Self::Add(n) => n + x,
            Self::Sub(n) => n - x,
        }
    }
    fn inv(&self, y: i64) -> i64 {
        match self {
            Self::Add(n) => y - n,
            Self::Sub(n) => n - y,
        }
    }
}

#[derive(PartialEq, Eq, Debug)]
enum Cond {
    Always,
    LT(i64),
    GT(i64),
}

#[derive(Debug)]
struct Instruction {
    op: Op,
    cond: Cond,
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
                    "<" => Cond::LT(i),
                    ">" => Cond::GT(i),
                    _ => Err(anyhow!("Not '<' or '>': {gl}"))?,
                }
            }
            [] => Cond::Always,
            _ => Err(anyhow!("More tokens at end: {}", tokens[5..].join(" ")))?,
        };
        Ok(Self { op, cond })
    }
}

fn part1(ins: &[Instruction]) -> i64 {
    ins.iter()
        .fold(2026, |acc, Instruction { op, cond }| match cond {
            Cond::Always => op.apply(acc),
            Cond::LT(n) if acc < *n => op.apply(acc),
            Cond::GT(n) if acc > *n => op.apply(acc),
            _ => acc,
        })
}

fn part2(ins: &[Instruction]) -> i64 {
    let mut ys = vec![(2026, 2026)];
    for i in ins.iter().rev() {
        dbg!(&ys, &i);
        ys = ys
            .par_iter()
            .flat_map(|&(lo, hi)| {
                let mut out = vec![];
                let (mut i_lo, mut i_hi) = (i.op.inv(lo), i.op.inv(hi));
                if i_lo > i_hi {
                    std::mem::swap(&mut i_lo, &mut i_hi);
                }
                match i.cond {
                    Cond::Always => out.push((i_lo, i_hi)),
                    Cond::LT(n) => {
                        if n < lo {
                            out.push((lo, hi));
                        } else {
                            let m = i.op.inv(n - 1);
                            out.push((i_lo.min(m), m.max(i_lo)));
                            out.push((n, hi));
                        }
                    }
                    Cond::GT(n) => {
                        if n > hi {
                            out.push((lo, hi));
                        } else {
                            let m = i.op.inv(n);
                            out.push((lo, n - 1));
                            out.push((m.min(i_hi), i_hi.max(m)));
                        }
                    }
                }
                out.into_par_iter()
            })
            .collect();
        ys.sort();
    }
    ys.into_iter().map(|(lo, hi)| hi - lo + 1).sum()
}

fn main() -> Result<(), Error> {
    let input = fs::read_to_string(concat!(env!("CARGO_MANIFEST_DIR"), "/", "test.txt"))
        .context("Can't read file")?
        .lines()
        .map(str::parse::<Instruction>)
        .collect::<Result<Vec<Instruction>, Error>>()?;
    println!("{}", part1(&input));
    println!("{:?}", part2(&input));
    Ok(())
}
