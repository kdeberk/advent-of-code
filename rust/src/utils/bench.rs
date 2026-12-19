use std::{
    fmt,
    time::{Duration, Instant},
};

pub struct Benchmark<T> {
    val: T,
    duration: Duration,
}

impl<T> fmt::Display for Benchmark<T>
where
    T: fmt::Display,
{
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let ns = self.duration.as_nanos();

        if ns < 1000 {
            write!(f, "{} ({}ns)", self.val, self.duration.as_nanos())
        } else if ns < 1_000_000 {
            write!(f, "{} ({}μs)", self.val, self.duration.as_micros())
        } else if ns < 1_000_000_000 {
            write!(f, "{} ({}ms)", self.val, self.duration.as_millis())
        } else {
            write!(f, "{} ({}s)", self.val, self.duration.as_secs())
        }
    }
}

pub fn benchmark<T, F: FnOnce() -> T>(f: F) -> Benchmark<T> {
    let start = Instant::now();
    let val = f();

    return Benchmark {
        val,
        duration: start.elapsed(),
    };
}
