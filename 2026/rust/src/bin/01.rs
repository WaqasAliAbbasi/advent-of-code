use std::collections::HashMap;

use advent_of_code::parse_into_list_of_numbers;

advent_of_code::solution!(1);

fn get_frequencies(input: &str) -> HashMap<u64, i32> {
    parse_into_list_of_numbers(input).fold(HashMap::new(), |mut map, num| {
        *map.entry(num).or_insert(0) += 1;
        map
    })
}

pub fn part_one(input: &str) -> Option<u64> {
    let frequencies = get_frequencies(input);
    let mut sorted: Vec<_> = frequencies.iter().collect();
    sorted.sort_by_key(|x| -1 * x.1);
    Some(sorted.iter().take(3).fold(1, |acc, x| acc * x.0))
}

pub fn part_two(input: &str) -> Option<u64> {
    let frequencies = get_frequencies(input);
    let mut sorted: Vec<_> = frequencies.iter().collect();
    sorted.sort_by_key(|x| x.1);
    Some(sorted.iter().take(3).fold(1, |acc, x| acc * x.0))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_part_one() {
        let result = part_one(&advent_of_code::template::read_file("examples", DAY));
        assert_eq!(result, Some(186276));
    }

    #[test]
    fn test_part_two() {
        let result = part_two(&advent_of_code::template::read_file("examples", DAY));
        assert_eq!(result, Some(193050));
    }
}
