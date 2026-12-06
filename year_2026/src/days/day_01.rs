use std::{collections::HashMap, fs};

fn input_to_vec() -> Vec<(i32, i32)> {
    let input_string = match fs::read_to_string("inputs/day_01.txt") {
        Ok(file) => file,
        Err(_) => "File not found".to_string(),
    };
    let input_vec = match input_string.lines().map(|s| s.parse::<i32>()).collect() {
        Ok(vec) => vec,
        Err(_) => Vec::new(),
    };

    let mut counter_map = HashMap::new();
    for i in input_vec {
        *counter_map.entry(i).or_insert(0) += 1;
    }
    counter_map.into_iter().collect()
}
pub fn part_1_solution() -> String {
    let mut top_three: Vec<(i32, i32)> = input_to_vec();
    top_three.sort_by(|a, b| b.1.cmp(&a.1));
    top_three.truncate(3);

    let result = top_three.into_iter().map(|a| a.0).product::<i32>();
    result.to_string()
}

pub fn part_2_solution() -> String {
    let mut top_three: Vec<(i32, i32)> = input_to_vec();
    top_three.sort_by(|a, b| a.1.cmp(&b.1));
    top_three.truncate(3);

    let result = top_three.into_iter().map(|a| a.0).product::<i32>();
    result.to_string()
}
