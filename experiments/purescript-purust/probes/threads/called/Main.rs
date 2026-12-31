pub fn doubled(n: i64) -> i64 {
    std::thread::spawn(move || n * 2).join().unwrap()
}
