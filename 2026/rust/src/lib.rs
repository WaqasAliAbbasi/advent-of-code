pub mod template;

// Use this file to add helper functions and additional modules.

pub fn parse_into_list_of_numbers(input: &str) -> impl Iterator<Item = u64> {
    input
        .lines()
        .into_iter()
        .map(|x| x.trim().parse::<u64>().unwrap())
}
