use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
};

type Digits = Vec<u8>;

fn parse_input(fname: &str) -> Result<Vec<Digits>, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    let digits = lines
        .iter()
        .map(|line| line.chars().map(|ch| ch as u8 - '0' as u8).collect())
        .collect::<Vec<Digits>>();

    Ok(digits)
}

/// Given a slice, determine the value and first position of the highest found.
fn max(digits: &[u8]) -> (u8, usize) {
    let mut max = 0u8;
    let mut pos = 0;
    for i in 0..digits.len() {
        if digits[i] > max {
            max = digits[i];
            pos = i;
        }
    }

    (max, pos)
}

/// Determines the highest possible number that can be constructed from digits, in order, but with gaps,
///  and stores the result in dst.
/// Recurses k times and reduces the size of both digits and dst each iteration. Keeps track of
///  first highest found in the current iteration, and recurses on the smaller slice
///  that comes after the first max found.
fn highest_voltage(digits: &[u8], dst: &mut [u8], k: usize) {
    if k == 1 {
        let (max, _pos) = max(digits);
        dst[0] = max;
        return;
    }

    let (max, pos) = max(&digits[0..digits.len() - (k - 1)]);
    dst[0] = max;
    highest_voltage(&digits[pos + 1..], &mut dst[1..], k - 1);
}

fn enable_batteries(digits: &[u8], k: usize) -> u64 {
    let mut dst = Vec::new();
    dst.resize(k, 0);
    highest_voltage(digits, &mut dst, k);

    let mut n = 0u64;
    for digit in dst {
        n = n * 10 + digit as u64;
    }

    n
}

fn part1(input: &Vec<Digits>) -> u64 {
    let mut sum = 0u64;
    for bank in input {
        sum += enable_batteries(&bank, 2);
    }

    sum
}

fn part2(input: &Vec<Digits>) -> u64 {
    let mut sum = 0u64;
    for bank in input {
        sum += enable_batteries(&bank, 12);
    }

    sum
}

pub fn day3() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_03.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 3: Lobby",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day3() {
    let input = parse_input("input/2025_03_test.txt").unwrap();

    assert_eq!(357, part1(&input));
    assert_eq!(3121910778619, part2(&input));
}
