use std::cmp;

use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
    range::InclusiveRange,
};

type Range = InclusiveRange<u64>;
type Input = (Vec<Range>, Vec<u64>);

fn parse_input(fname: &str) -> Result<Input, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    let idx = match lines.iter().position(|line| *line == "") {
        Some(idx) => idx,
        None => {
            return Err(InputError::InvalidContents(String::from(
                "could not find empty line indicating end of ranges",
            )));
        }
    };

    let ranges = lines[0..idx]
        .iter()
        .map(|line| InclusiveRange::from_line(line))
        .collect();

    let ranges = match ranges {
        Ok(ranges) => merge_overlapping_ranges(ranges),
        Err(e) => return Err(e),
    };

    let ingredients = lines[idx + 1..]
        .iter()
        .map(|line| match line.parse::<u64>() {
            Ok(n) => Ok(n),
            Err(e) => Err(InputError::InvalidContents(format!(
                "could not parse digits: {e}"
            ))),
        })
        .collect();

    let ingredients = match ingredients {
        Ok(ingredients) => ingredients,
        Err(e) => return Err(e),
    };

    Ok((ranges, ingredients))
}

/// Sort the ranges and then reduce them by comparing adjacent items to see if they (partially) overlap. If
///  they do, merge both into a single item.
fn merge_overlapping_ranges(ranges: Vec<Range>) -> Vec<Range> {
    let mut ranges = ranges.clone();
    ranges.sort_by(|a, b| a.first.cmp(&b.first));

    ranges
        .into_iter()
        .fold(&mut Vec::<Range>::new(), |acc, cur| {
            match acc.last_mut() {
                None => acc.push(cur),
                Some(range) => {
                    if range.overlap(cur) {
                        *range = range.merge(cur).unwrap();
                    } else {
                        acc.push(cur);
                    }
                }
            };

            return acc;
        })
        .to_owned()
}

#[test]
fn test_merge_overlapping_ranges() {
    assert_eq!(
        vec![Range::new(1, 5)],
        merge_overlapping_ranges(vec![Range::new(1, 3), Range::new(2, 5)])
    );
    assert_eq!(
        vec![Range::new(1, 3), Range::new(4, 5)],
        merge_overlapping_ranges(vec![Range::new(1, 3), Range::new(4, 5)])
    );
}

/// Given a sorted and reduced list of ranges, use binary search to find a range for each ingredient.
fn part1((ranges, ingredients): &Input) -> u64 {
    let mut count = 0;

    for ingredient in ingredients {
        let range = ranges.binary_search_by(|range| {
            if range.contains(ingredient) {
                cmp::Ordering::Equal
            } else if range.first < *ingredient {
                cmp::Ordering::Less
            } else {
                cmp::Ordering::Greater
            }
        });

        match range {
            Ok(_) => count += 1,
            Err(_) => (),
        };
    }

    count
}

/// Given a sorted and reduced list of ranges, determine the size of each (which is simply 1 + last - first).
fn part2((ranges, _): &Input) -> u64 {
    ranges
        .into_iter()
        .map(|range| range.size())
        .fold(0, |acc, cur| acc + cur)
}

pub fn day5() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_05.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 5: Cafeteria",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day5() {
    let input = parse_input("input/2025_05_test.txt").unwrap();

    assert_eq!(3, part1(&input));
    assert_eq!(14, part2(&input));
}
