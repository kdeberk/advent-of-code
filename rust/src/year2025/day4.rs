use std::collections::VecDeque;

use crate::utils::{
    bench::{Benchmark, benchmark},
    error::InputError,
    input::read_lines,
};

type Grid = Vec<Vec<char>>;
type Pos = (i32, i32);

fn parse_input(fname: &str) -> Result<Grid, InputError> {
    let lines = match read_lines(fname) {
        Ok(lines) => lines,
        Err(e) => return Err(e),
    };

    let grid: Grid = lines
        .into_iter()
        .map(|line| line.chars().collect())
        .collect();

    Ok(grid)
}

fn is_paper_roll(grid: &Grid, (x, y): Pos) -> bool {
    let row = match grid.get(y as usize) {
        Some(row) => row,
        None => return false,
    };

    match row.get(x as usize) {
        Some('@') => true,
        Some(_) => false,
        None => false,
    }
}

/// Iterate over the 8 neighbors and check if the value is '@'
fn count_neighbors(grid: &Grid, (x, y): Pos) -> usize {
    let mut count = 0;
    for (dx, dy) in NEIGHBORS {
        if is_paper_roll(grid, (x + dx, y + dy)) {
            count += 1;
        }
    }

    count
}

/// Modify the grid and replace the paper roll at the given position by replacing the value with 'X'
fn remove_paper_roll(grid: &mut Grid, (x, y): Pos) -> &mut Grid {
    let row = grid.get_mut(y as usize).unwrap();
    let cell = row.get_mut(x as usize).unwrap();
    *cell = 'X';

    return grid;
}

/// Deltas for x and y, for each of the 8 neighbors.
static NEIGHBORS: [(i32, i32); 8] = [
    (-1, -1),
    (-1, 0),
    (-1, 1),
    (0, -1),
    (0, 1),
    (1, -1),
    (1, 0),
    (1, 1),
];

/// Check every cell in the grid and for each cell containing a paper roll, count how many of their neighbors also
///  contain paper rolls.
fn part1(grid: &Grid) -> u64 {
    let mut count = 0;
    for (y, row) in grid.iter().enumerate() {
        for (x, cell) in row.iter().enumerate() {
            let pos = (x as i32, y as i32);
            if *cell == '@' && count_neighbors(grid, pos) < 4 {
                count += 1;
            }
        }
    }

    count
}

/// Check every cell in the grid. Cells that contain a removable paper roll are placed on the queue and eventually
///  removed from the grid.
fn part2(mut grid: &mut Grid) -> u64 {
    let mut q = VecDeque::new();
    for (y, row) in grid.iter().enumerate() {
        for (x, cell) in row.iter().enumerate() {
            let pos = (x as i32, y as i32);
            if *cell == '@' && count_neighbors(grid, pos) < 4 {
                q.push_back((x as i32, y as i32));
            }
        }
    }

    let mut count = 0;
    while 0 < q.len() {
        let pos = q.pop_front().unwrap();
        if !is_paper_roll(grid, pos) {
            continue;
        }

        grid = remove_paper_roll(grid, pos);
        count += 1;

        for (dx, dy) in NEIGHBORS {
            let npos = (pos.0 + dx, pos.1 + dy);
            if is_paper_roll(grid, npos) && count_neighbors(grid, npos) < 4 {
                q.push_back(npos);
            }
        }
    }

    count
}

pub fn day4() -> Result<(&'static str, Benchmark<u64>, Benchmark<u64>), InputError> {
    let mut input = match parse_input("input/2025_04.txt") {
        Ok(input) => input,
        Err(e) => return Err(e),
    };

    Ok((
        "Day 4: Printing Department",
        benchmark(|| part1(&input)),
        benchmark(|| part2(&mut input)),
    ))
}

#[test]
fn test_day4() {
    let mut input = parse_input("input/2025_04_test.txt").unwrap();

    assert_eq!(13, part1(&input));
    assert_eq!(43, part2(&mut input));
}
