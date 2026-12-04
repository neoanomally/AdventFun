use std::{collections::{HashMap, VecDeque}, sync::LazyLock};

use crate::advent_io::advent_file;


static PATTER: LazyLock<HashMap<char, usize>> = LazyLock::new(||
        HashMap::from([('r', 1), ('o', 2), ('y', 3), ('g', 4), ('b', 5), ('v', 6)])
    );

pub fn run(env: String) {
    let data: String = match env.as_str() { 
        "test" => advent_file::read2026("test_day2_input").first().unwrap().clone(),
        "prod" => advent_file::read2026("day2_input").first().unwrap().clone(),
        _ => {
            panic!("ERROR no env set: test or prod options")
        }
    };

    let mapping = create_count(&data);

    let mut current_waypoint: char = 'r';
    let mut total_distance: usize = 0;

    for waypoint in data.chars() {
        // Remove anything lower than the current position
        // println!("LOOKING AT WAYPOINT: {waypoint}");
        // mapping.entry(waypoint)
        //     .and_modify(|positions| {
        //         while positions.front().is_some_and(|value| *value <= current_step) {
        //             positions.pop_front();
        //         }
        //     });
        //
        // // Take the next highest position
        // let next_entry  = mapping.get_mut(&waypoint)
        //     .expect("Mapping should contain every color entry.")
        //     .pop_front()
        total_distance += distance(current_waypoint, waypoint);
        current_waypoint = waypoint;
    }

    let distance_part_two = calculate_part_two(mapping);

    println!("Total Distance travelled for part 1: {total_distance}");
    println!("Total Distance travelled for part 2: {distance_part_two}");
}

pub fn calculate_part_two(mapping: HashMap<char, i32>) -> i64 {
    let mut step_distance: i64 = 0;

    let mut current_stepping = 'r';
    let remaining_colors = VecDeque::from(['r', 'v', 'b', 'g', 'y', 'o']);

    for color in remaining_colors {
        if !mapping.contains_key(&color) {
            continue;
        }

        let distance = i64::try_from(distance(current_stepping, color)).unwrap();
        step_distance += distance;
        let total_times = mapping.get(&color).unwrap() - 1;
        step_distance += i64::from(total_times * 6);

        current_stepping = color;
    }

    step_distance
}

pub fn distance(current: char, next: char) -> usize {
    let next_idx = PATTER.get(&next).unwrap();
    let current_idx = PATTER.get(&current).unwrap();

    if next_idx > current_idx {
        next_idx - current_idx
    } else {
        // 6 because of the size of the index;
        6 - current_idx + next_idx
    }
}

// TODO: Turn the mapping so that we have the total count of each letter. Then startting with 
// red create a mapping so that we have the number of each chare 
pub fn create_count(data: &String) -> HashMap<char, i32> {
    let mut mapping: HashMap<char, i32> = HashMap::new();

    for next in data.chars() {
        *mapping.entry(next).or_default() += 1;
    }

    println!("{:?}", mapping);
    mapping
}

#[allow(unused)]
pub fn make_mapping(data: String) -> HashMap<char, VecDeque<usize>> {
    let mut mapping: HashMap<char, VecDeque<usize>> = HashMap::new();

    for (step, next) in data.char_indices() {
        mapping.entry(next).or_default()
            .push_back(step + 1);
    }

    mapping
}

#[cfg(test)]
mod tests {
    use super::*;


    #[test]
    fn test_distance() {
        let test_one = distance('r', 'v');
        let test_two = distance('v', 'r');
        let test_three  = distance('v', 'v');

        assert_eq!(test_one, 5);
        assert_eq!(test_two, 1);
        assert_eq!(test_three, 6);
    }
}

