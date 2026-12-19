mod utils;
mod year2025;

fn main() {
    // Support command line config
    // year:* or year:day

    let days = vec![
        year2025::day1::day1,
        year2025::day2::day2,
        year2025::day3::day3,
        year2025::day4::day4,
        year2025::day5::day5,
        year2025::day6::day6,
        year2025::day7::day7,
        year2025::day8::day8,
    ];

    for day in days {
        let result = day();
        match result {
            Ok((title, part1, part2)) => println!("{title}:\n  Part 1: {part1}\n  Part 2: {part2}"),
            Err(e) => println!("Error: {e}"),
        }
    }
}
