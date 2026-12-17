use std::fs;

#[derive(Clone, Debug, PartialEq, Eq)]
enum GridItem {
    Point,
    Space,
}

#[derive(Clone, Debug, PartialEq, Eq)]
struct Grid {
    data: Vec<GridItem>,
    height: usize,
    width: usize,
}

impl Grid {
    fn row(&self, row: usize) -> Option<Vec<GridItem>> {
        let start = self.width * row;
        let end = start + self.width;

        if row >= self.height {
            None
        } else {
            Some(self.data[start..end].to_vec())
        }
    }

    fn get(&self, row: usize, col: usize) -> Option<&GridItem> {
        if row >= self.height || col >= self.width {
            return None;
        }
        self.data.get(row * self.width + col)
    }

    fn calc_upright_squares(&self) -> u32 {
        let mut squares = 0;
        for row_index in 0..(self.height - 1) {
            let Some(row) = self.row(row_index) else {
                continue;
            };

            for (col_index, item) in row.into_iter().enumerate() {
                if item == GridItem::Point {
                    for down in row_index + 1..self.height {
                        if self.get(down, col_index) == Some(&GridItem::Point) {
                            let right = (down - row_index) + col_index;
                            if self.get(down, right) == Some(&GridItem::Point)
                                && self.get(row_index, right) == Some(&GridItem::Point)
                            {
                                squares += 1;
                            }
                        }
                    }
                }
            }
        }

        squares
    }

    fn calc_all_squares(&self) -> u32 {
        let mut squares = 0;
        for row_index in 0..(self.height - 1) {
            let Some(row) = self.row(row_index) else {
                continue;
            };

            for (col_index, item) in row.into_iter().enumerate() {
                if item == GridItem::Point {
                    for down in row_index + 1..self.height {
                        for down_horizontal_shift in col_index..self.width {
                            if self.get(down, down_horizontal_shift) == Some(&GridItem::Point) {
                                let distance: (isize, isize) = (
                                    down as isize - row_index as isize,
                                    down_horizontal_shift as isize - col_index as isize,
                                );
                                let (third_point, fourth_point) = (
                                    (
                                        down as isize - distance.1,
                                        down_horizontal_shift as isize + distance.0,
                                    ),
                                    (
                                        row_index as isize - distance.1,
                                        col_index as isize + distance.0,
                                    ),
                                );

                                if self.get(third_point.0 as usize, third_point.1 as usize)
                                    == Some(&GridItem::Point)
                                    && self.get(fourth_point.0 as usize, fourth_point.1 as usize)
                                        == Some(&GridItem::Point)
                                {
                                    squares += 1;
                                }
                            }
                        }
                    }
                }
            }
        }

        squares
    }
}

fn parse_file_to_grid() -> Grid {
    let mut data: Vec<GridItem> = Vec::new();
    let mut height: usize = 0;

    let input_string = match fs::read_to_string("inputs/day_03.txt") {
        Ok(string) => string,
        Err(_) => "".to_string(),
    };

    for line in input_string.lines() {
        line.chars().for_each(|char| match char {
            '.' => data.push(GridItem::Space),
            '#' => data.push(GridItem::Point),
            _ => (),
        });
        height += 1
    }

    let width = if height == 0 { 0 } else { data.len() / height };

    return Grid {
        data,
        height,
        width,
    };
}

pub fn part_1_solution() -> String {
    let grid = parse_file_to_grid();
    let squares = grid.calc_upright_squares();

    squares.to_string()
}

pub fn part_2_solution() -> String {
    let grid = parse_file_to_grid();
    let squares = grid.calc_all_squares();

    squares.to_string()
}
