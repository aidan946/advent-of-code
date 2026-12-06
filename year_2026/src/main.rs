mod days;
use days::{day_01, day_02};

fn main() {
    println!("Day 01 - Part 1: {}", day_01::part_1_solution());
    println!("Day 01 - Part 2: {}", day_01::part_2_solution());
    println!("Day 02 - Part 1: {}", day_02::part_1_solution());
    println!("Day 02 - Part 2: {}", day_02::part_2_solution());
}
