pub fn nowMs() -> f64 {
    use std::sync::OnceLock;
    use std::time::Instant;
    static START: OnceLock<Instant> = OnceLock::new();
    START.get_or_init(Instant::now).elapsed().as_secs_f64() * 1000.0
}

pub fn threadName() -> String {
    let t = std::thread::current();
    format!("{:?}/{}", t.id(), t.name().unwrap_or("?"))
}
