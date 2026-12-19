use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
    range::InclusiveRange,
};

type Input = Vec<String>;

fn parse_input(fname: &str) -> Result<Input, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    if lines.len() == 0 {
        return Err(InputError::InvalidContents(String::from("missing content")));
    }

    let max_len = lines.iter().map(|line| line.len()).max().unwrap();
    let lines = lines
        .into_iter()
        .map(|line| format!("{:width$}", line, width = max_len))
        .collect();

    Ok(lines)
}

fn determine_column_ranges(input: &Input) -> Vec<InclusiveRange<usize>> {
    let mut indices = input
        .last()
        .unwrap()
        .match_indices(|char| char == '+' || char == '*')
        .map(|(idx, _str)| idx)
        .collect::<Vec<usize>>();

    let max = input.iter().map(|line| line.len()).max().unwrap();
    // Make sure the last range also appears in windows(2)
    indices.push(max + 1);

    indices
        .windows(2)
        .map(|w| InclusiveRange::new(w[0], w[1] - 1))
        .collect()
}

fn combine_numbers(op: char, numbers: &Vec<u64>) -> u64 {
    return match op {
        '*' => numbers.iter().fold(1, |acc, cur| acc * cur),
        '+' => numbers.iter().fold(0, |acc, cur| acc + cur),
        _ => panic!("unrecognized op {}", op),
    };
}

/// Split the lines into wide columns. For each line with such a column, grab and combine
///  the digits for each line and sum or multiply them.
fn part1(input: &Input) -> u64 {
    let cols = determine_column_ranges(input);

    let mut sum = 0;
    for col in cols {
        let numbers = input[0..input.len() - 1]
            .iter()
            .map(|row| {
                let mut number = 0u64;
                for x in col.first..col.last {
                    let b = row.as_bytes()[x];
                    if b == 0x20 {
                        continue;
                    };

                    number = 10 * number + (b - '0' as u8) as u64;
                }

                number
            })
            .collect();

        let op = input[input.len() - 1].as_bytes()[col.first] as char;
        sum += combine_numbers(op, &numbers);
    }

    sum
}

/// Split the lines into wide columns. For each column inside a wide column, grab and combine
///  the digits and sum or multiply them.
fn part2(input: &Input) -> u64 {
    let cols = determine_column_ranges(input);

    let mut sum = 0u64;
    for col in cols {
        let numbers = (col.first..col.last)
            .map(|x| {
                let mut number = 0u64;
                for row in &input[0..input.len() - 1] {
                    let b = row.as_bytes()[x];
                    if b == 0x20 {
                        continue;
                    };

                    number = 10 * number + (b - '0' as u8) as u64
                }

                number
            })
            .collect();

        let op = input[input.len() - 1].as_bytes()[col.first] as char;
        sum += combine_numbers(op, &numbers);
    }

    sum
}

pub fn day6() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_06.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 6: Trash Compactor",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day6() {
    let input = parse_input("input/2025_06_test.txt").unwrap();

    assert_eq!(4277556, part1(&input));
    assert_eq!(3263827, part2(&input));
}
