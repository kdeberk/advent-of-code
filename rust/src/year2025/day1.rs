use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
};

type Rotation = i32;

fn parse_input(fname: &str) -> Result<Vec<Rotation>, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    let rotations = lines
        .iter()
        .map(|line| {
            let mut chs = line.chars();

            let dir = match chs.next() {
                Some(dir) => dir,
                None => return Err(InputError::InvalidContents(String::from("empty string"))),
            };

            let magnitude = match chs.collect::<String>().parse::<i32>() {
                Ok(number) => number,
                Err(e) => {
                    return Err(InputError::InvalidContents(format!(
                        "could not parse digits: {e}"
                    )));
                }
            };

            match dir {
                'L' => Ok(-1 * magnitude),
                'R' => Ok(magnitude),
                _ => Err(InputError::InvalidContents(format!(
                    "Unknown direction {dir}"
                ))),
            }
        })
        .collect::<Result<Vec<Rotation>, InputError>>();

    rotations
}

/// Simply keep adding or subtracting the magnitude to the current dial value. This value
///  can roam outside the [0, 100) range.
/// Increment a counter every time the dial value is divisible by 100.
fn part1(rotations: &Vec<Rotation>) -> u64 {
    let mut zero_count = 0u64;
    let mut dial = 50i32;
    for rotation in rotations {
        dial += rotation;

        if (dial % 100) == 0 {
            zero_count += 1;
        }
    }

    zero_count
}

/// Keeping adding the magnitudes, but restrict the range of dial to [0, 100) using `rem_euclid`.
/// Sum the full rotations and deal with the remainder by checking if we didn't end up on the
///  other side of the '0' value.
fn part2(rotations: &Vec<Rotation>) -> u64 {
    let mut zero_count = 0u64;
    let mut dial = 50;
    for rotation in rotations {
        let full = rotation.abs() / 100;
        let rem = rotation % 100;

        zero_count += full as u64;

        let next_dial = dial + rem;

        if dial == 0 {
            // Skip double counting traversals
        } else if *rotation < 0 && next_dial <= 0 {
            zero_count += 1
        } else if 0 < *rotation && 100 <= next_dial {
            zero_count += 1
        }

        // Using rem_euclid instead of % because we want a number 0 <= n < 100
        dial = next_dial.rem_euclid(100);
    }

    zero_count
}

pub fn day1() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_01.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 1: Secret Entrance",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day1() {
    let input = parse_input("input/2025_01_test.txt").unwrap();

    assert_eq!(3, part1(&input));
    assert_eq!(6, part2(&input));
}
