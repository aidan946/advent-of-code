use std::fs;

fn input_to_string() -> String {
    match fs::read_to_string("inputs/day_02.txt") {
        Ok(file) => file,
        Err(_) => "File not found".to_string(),
    }
}

fn char_to_index(x: char) -> i32 {
    match x {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => 0,
    }
}

fn calculate_char_distance(first_char: char, second_char: char) -> i32 {
    let first_index = char_to_index(first_char);
    let second_index = char_to_index(second_char);

    match second_index - first_index {
        diff @ ..=0 => 6 - diff.abs(),
        diff => diff,
    }
}

pub fn part_1_solution() -> String {
    let input_string = input_to_string();
    let mut result: i32 = 0;
    result += calculate_char_distance('r', input_string.chars().nth(0).unwrap());

    for (current, next) in input_string.chars().zip(input_string.chars().skip(1)) {
        if next != '\n' {
            result += calculate_char_distance(current, next);
        }
    }
    result.to_string()
}

pub fn part_2_solution() -> String {
    let input_string = optimised_string(input_to_string());

    let mut result: i32 = 0;
    result += calculate_char_distance('r', input_string.chars().nth(0).unwrap());

    for (current, next) in input_string.chars().zip(input_string.chars().skip(1)) {
        if next != '\n' {
            result += calculate_char_distance(current, next);
        }
    }
    result.to_string()
}

fn optimised_string(input: String) -> String {
    let mut sorted_string: Vec<char> = input.chars().collect();

    sorted_string.sort_by_key(|c| match c {
        'r' => 0,
        'v' => 1,
        'b' => 2,
        'g' => 3,
        'y' => 4,
        'o' => 5,
        _ => 6,
    });

    sorted_string.into_iter().collect()
}
