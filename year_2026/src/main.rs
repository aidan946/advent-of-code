mod days;
use days::{day_01, day_02, day_03, day_04};

fn main() {
    println!("Day 01 - Part 1: {}", day_01::part_1_solution());
    println!("Day 01 - Part 2: {}", day_01::part_2_solution());
    println!("Day 02 - Part 1: {}", day_02::part_1_solution());
    println!("Day 02 - Part 2: {}", day_02::part_2_solution());
    println!("Day 03 - Part 1: {}", day_03::part_1_solution());
    println!("Day 03 - Part 2: {}", day_03::part_2_solution());
    println!("Day 04 - Part 1: {}", day_04::part_1_solution());
    println!("Day 04 - Part 2: {}", day_04::part_2_solution());
}
