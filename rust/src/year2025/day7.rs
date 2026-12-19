use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
};

type Beams = Vec<u64>;
type Splitters = Vec<bool>;
type Input = (Beams, Vec<Splitters>);

fn parse_input(fname: &str) -> Result<Input, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    if lines.len() == 0 {
        return Err(InputError::InvalidContents(String::from("missing content")));
    }

    let source = lines[0]
        .chars()
        .map(|ch| if ch == 'S' { 1 } else { 0 })
        .collect();

    let splitters = lines[1..]
        .into_iter()
        .map(|line| line.chars().map(|ch| ch == '^').collect())
        .collect();

    Ok((source, splitters))
}

/// Apply row by row: if a beam and a splitter are on the same x-coordinate, then split the beam into two.
/// Keep track of how often we split and count how many beam paths ended up on each x-coordinate.
/// We use a Dynamic Programming technique to count the paths.
fn apply_splitters(beams: &Beams, splitters: &Splitters) -> (Beams, u64) {
    let mut n_splits = 0;
    let mut next_beams = beams.clone();
    for (idx, split) in splitters.iter().enumerate() {
        if *split && 0 < beams[idx] {
            next_beams[idx - 1] += beams[idx];
            next_beams[idx] = 0;
            next_beams[idx + 1] += beams[idx];
            n_splits += 1;
        }
    }

    (next_beams, n_splits)
}

fn part1((beams, splitters): &Input) -> u64 {
    let mut count = 0;

    splitters
        .into_iter()
        .fold(beams.clone(), |beams, splitters| {
            let (beams, n_splits) = apply_splitters(&beams, splitters);
            count += n_splits;

            beams
        });

    count
}

fn part2((beams, splitters): &Input) -> u64 {
    let beams = splitters
        .into_iter()
        .fold(beams.clone(), |beams, splitters| {
            let (beams, _) = apply_splitters(&beams, splitters);
            beams
        });

    beams.iter().sum()
}

pub fn day7() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let input = match parse_input("input/2025_07.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 7: Laboratories",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&input)),
    ))
}

#[test]
fn test_day7() {
    let input = parse_input("input/2025_07_test.txt").unwrap();

    assert_eq!(21, part1(&input));
    assert_eq!(40, part2(&input));
}
