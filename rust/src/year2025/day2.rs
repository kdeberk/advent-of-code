use std::collections::HashSet;

use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_content,
    range::InclusiveRange,
};

type Range = InclusiveRange<u64>;

fn parse_input(fname: &str) -> Result<Vec<Range>, InputError> {
    let content = match read_content(fname) {
        Ok(content) => content,
        Err(e) => return Err(e),
    };

    let ranges = content
        .split(",")
        .map(|line| InclusiveRange::from_line(line))
        .collect::<Result<Vec<Range>, InputError>>();

    ranges
}

/// Calculate the number that we need to multiply the prefix with to make it repeat.
/// This number will contain only the digits 1 and  0, e.g. to repeat a single digit twice, the factor is 11,
///  to repeat two digits twice: 101, etc.
fn repeat_factor(n_digits: u64, k: u64) -> u64 {
    let p = 10u64.pow(n_digits as u32 / k as u32);

    let mut f = 1;
    for _ in 1..k {
        f = f * p + 1;
    }

    f
}

/// Returns the next number with k blocks of repeating digits after start.
fn next_repeating_digits(start: u64, k: u64) -> u64 {
    let n_digits = start.ilog10() as u64 + 1;
    if n_digits % k == 0 {
        let f = repeat_factor(n_digits, k);
        let pre1 = start / 10u64.pow(n_digits as u32 - (n_digits / k) as u32);
        let cand = pre1 * f;
        if start <= cand {
            return cand;
        }

        let pre2 = pre1 + 1;
        if pre1.ilog10() == pre2.ilog10() {
            return pre2 * f;
        }
    }

    return next_repeating_digits(10u64.pow(n_digits as u32), k);
}

#[test]
fn test_next_repeating_digits() {
    assert_eq!(11, next_repeating_digits(9, 2));
    assert_eq!(11, next_repeating_digits(11, 2));
    assert_eq!(22, next_repeating_digits(12, 2));
    assert_eq!(111, next_repeating_digits(9, 3));
    assert_eq!(111, next_repeating_digits(99, 3));
    assert_eq!(1010, next_repeating_digits(111, 2));
    assert_eq!(1111, next_repeating_digits(111, 4));
    assert_eq!(123123, next_repeating_digits(123122, 2));
    assert_eq!(124124, next_repeating_digits(123124, 2));
}

/// Take the first n/2 digits and double them by multiplying with something similar to 101.
fn part1(ranges: &Vec<Range>) -> u64 {
    let mut sum = 0;
    for range in ranges {
        let mut cur = next_repeating_digits(range.first, 2);
        while cur <= range.last {
            sum += cur;
            cur = next_repeating_digits(cur + 1, 2);
        }
    }

    sum
}

/// Take the first n/k digits and repeat them k times by multiplying with something similar to 101. Increment this prefix to get to the next number. To not
///  double-count some numbers that can be generated in multiple ways (e.g. 2222 which can be generated via '22'*2 and '2'*4),
///  we use a hash to detect duplicates.
fn part2(ranges: &Vec<Range>) -> u64 {
    let mut sum = 0;
    for range in ranges {
        let n_start_digits = range.first.ilog10() as u64 + 1;
        let n_end_digits = range.last.ilog10() as u64 + 1;

        let mut h = HashSet::new();
        for k in 2..=n_end_digits {
            if 0 < n_start_digits % k && 0 < n_end_digits % k {
                continue;
            }

            let mut cur = next_repeating_digits(range.first, k);
            while cur <= range.last {
                h.insert(cur);

                cur = next_repeating_digits(cur + 1, k);
            }
        }

        for x in h {
            sum += x;
        }
    }

    sum
}

pub fn day2() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_02.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 2: Gift Shop",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day2() {
    let input = parse_input("input/2025_02_test.txt").unwrap();

    assert_eq!(1227775554, part1(&input));
    assert_eq!(4174379265, part2(&input));
}
