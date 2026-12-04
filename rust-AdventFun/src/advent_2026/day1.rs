use std::collections::HashMap;

use crate::advent_io::advent_file;

pub fn run_with_data() {
    let data = advent_file::read2026("day1_input");
    
    run(&data);
}


#[allow(unused)]
pub fn run_with_test_data() {
    let data: Vec<String> = advent_file::read2026("test_day1_input");

    run(&data)
}


pub fn run(data: &[String]) {
    // TODO Should be a priority queue probably
    let mut count: HashMap<i64, i32> = HashMap::new();

    for line in data {
        let key: i64 = line.trim().parse::<i64>().unwrap();

        if let Some(value) = count.get_mut(&key) {
            *value += 1;
        } else {
            count.insert(key, 1);
        }

    }

    let mut count_vec: Vec<_> = count.iter().collect();
    count_vec.sort_by(|a, b| b.1.cmp(a.1));

    let most_three: i64 = count_vec.iter().take(3).map(|v| v.0)
        .product();
    count_vec.sort_by(|a, b| a.1.cmp(b.1));

    let least_three: i64 = count_vec.iter().take(3).map(|v| v.0).product();
    
    println!("Results From Most Three Multiply: {}\nResults for Least Three Multiply: {}", most_three, least_three);
}
