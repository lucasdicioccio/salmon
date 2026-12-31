use std::fmt::Write;

pub fn doubled(n: i64) -> i64 {
    std::thread::spawn(move || n * 2).join().unwrap()
}

pub fn greeting(name: &str) -> String {
    let mut s = String::new();
    s.write_str("hello ").unwrap();
    s.write_str(name).unwrap();
    s
}
