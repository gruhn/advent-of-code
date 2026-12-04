use std::fs;
use std::collections::BTreeSet;

type Grid = Vec<BTreeSet<i32>>;

fn parse() -> Option<Grid> {
  let input = fs::read_to_string("input/03.txt").ok()?;
  let lines: Vec<&str> = input.lines().collect();

  let height = lines.len();
  let mut rows: Vec<BTreeSet<i32>> = vec![BTreeSet::new(); height];

  for (row, line) in lines.iter().enumerate() {
    for (col, char) in line.chars().enumerate() {
      if char == '#' {
        rows[row].insert(col as i32);
      }
    }
  }

  Some(rows)
}

fn contains(x: i32, y: i32, rows: &Grid) -> bool {
  0 <= x && 0 <= y && y < rows.len() as i32 && rows[y as usize].contains(&x)
}

fn main() {
  let rows = parse().unwrap();

  let mut part1_count = 0;
  let mut part2_count = 0;

  for (y1, row1) in rows.iter().enumerate() {
    for &x1 in row1.iter() {
      for y2 in y1..rows.len()-1 {
        for &x2 in &rows[y2] {
          if x1 < x2 {
            let x_diff = x2 - x1;
            let y_diff = (y2 - y1) as i32;

            // bottom/left corner:
            let x3 = x1 - y_diff;
            let y3 = y1 as i32 + x_diff;

            // bottom/right corner:
            let x4 = x3 + x_diff;
            let y4 = y3 + y_diff;

            if contains(x3, y3, &rows) && contains(x4, y4, &rows) {
              if y_diff == 0 {
                part1_count += 1;
              }
              part2_count += 1;
            }
          }
        }
      }
    }
  }

  println!("Part 1: {part1_count}");
  println!("Part 2: {part2_count}");
}
