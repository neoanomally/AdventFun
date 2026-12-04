use std::env;

mod advent_io;
mod advent_2025;
mod advent_2026;

#[allow(clippy::uninlined_format_args)]
fn main() { 
    let args: Vec<String> = env::args().collect();
    let mut args_iter = args.iter();
    args_iter.next();
    let mut day = "0";
    let mut year = "2025";

    // TODO Implement test 
    println!("Args: {:?}", args);
    while let Some(ref mut arg) = args_iter.next() {
        match arg.as_str() { 
            "--day" => {
                day = args_iter.next().expect("Expect a parameter for day");
            },
            "--year" => {
                year = args_iter.next().expect("Expect a parameter for year")
            },
            value => println!("Arg: {} unexpected. Usage for specific day include --day #", value)
        }
    }

    match year {
        "2025" => run_2025(day),
        "2026" => run_2026(day),
        _      => (),
    }
}

fn run_2026(day: &str) {
    match day { 
        "1" => advent_2026::day1::run_with_data(),
        "2" => advent_2026::day2::run(String::from("prod")),
        rest => {
            println!("Invalid or unimplemented --day: {}", rest);
            advent_2026::day2::run(String::from("test"));
        }
    }
}

fn run_2025(day: &str) {
    match day {
        "1" => advent_2025::day1::run_day_one_all(),
        "2" => advent_2025::day2::run_with_data(),
        "3" => advent_2025::day3::run_with_data(),
        "4" => advent_2025::day4::run_with_data(),
        "5" => advent_2025::day5::run_with_data(),
        "6" => advent_2025::day6::run_with_data(),
        "7" => advent_2025::day7::run_with_data(),
        "8" => advent_2025::day8::run_with_data(),
        "9" => advent_2025::day9::run_with_data(),
        "10"=> advent_2025::day10::run_with_data(),
        "11" => advent_2025::day11::run_with_data(),
        "12" => advent_2025::day12::run_with_data(),
        rest => {
            println!("Invalid or unimplemented --day: {}", rest);
            advent_2025::day12::run_with_data();
        }
    }
}
