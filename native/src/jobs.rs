//! Only owned data crosses the Emacs call boundary. The main thread never
//! waits on the workers. A consumed or cancelled ticket cannot be reused.
use std::collections::{HashMap, VecDeque, hash_map::Entry};
use std::sync::{Arc, Condvar, Mutex, OnceLock, atomic::{AtomicBool, Ordering}};
use emacs::{defun, Result};
use crate::{Options, run};

struct Work {
    id: i64,
    original: String,
    modified: String,
    options: Options,
    cancel: Arc<AtomicBool>,
}

#[derive(Default)]
struct Queue {
    serial: i64,
    jobs: HashMap<i64, (Arc<AtomicBool>, Option<String>)>,
    waiting: VecDeque<Work>,
}

static POOL: OnceLock<(Mutex<Queue>, Condvar)> = OnceLock::new();

fn worker() {
    let (queue, ready) = POOL.wait();
    loop {
        let work = {
            let mut lock = queue.lock().unwrap();
            while lock.waiting.is_empty() { lock = ready.wait(lock).unwrap(); }
            lock.waiting.pop_front().unwrap()
        };
        let result = run(work.original, work.modified, work.options, &work.cancel);
        if let Some(job) = queue.lock().unwrap().jobs.get_mut(&work.id) {
            job.1 = Some(result);
        }
    }
}

fn pool() -> &'static (Mutex<Queue>, Condvar) {
    POOL.get_or_init(|| {
        for _ in 0..2 { std::thread::spawn(worker); }
        Default::default()
    })
}

#[defun]
fn compute(original: String, modified: String, options: String) -> Result<String> {
    Ok(run(original, modified, serde_json::from_str(&options)?, &AtomicBool::new(false)))
}

#[defun]
fn submit(original: String, modified: String, options: String) -> Result<i64> {
    let options = serde_json::from_str(&options)?;
    let (queue, ready) = pool();
    let mut lock = queue.lock().unwrap();
    if lock.jobs.len() >= 64 { return Err(emacs::Error::msg("Diff job queue full")); }
    lock.serial += 1;
    let id = lock.serial;
    let cancel = Arc::new(AtomicBool::new(false));
    lock.jobs.insert(id, (cancel.clone(), None));
    lock.waiting.push_back(Work { id, original, modified, options, cancel });
    ready.notify_one();
    Ok(id)
}

#[defun]
fn poll(id: i64) -> Result<Option<String>> {
    let mut lock = pool().0.lock().unwrap();
    let Entry::Occupied(mut entry) = lock.jobs.entry(id) else {
        return Err(emacs::Error::msg("Unknown diff ticket"));
    };
    let value = entry.get_mut().1.take();
    if value.is_some() {
        entry.remove();
    }
    Ok(value)
}

#[defun]
fn cancel(id: i64) -> Result<()> {
    let mut lock = pool().0.lock().unwrap();
    if let Some((flag, _)) = lock.jobs.remove(&id) {
        flag.store(true, Ordering::Relaxed);
        lock.waiting.retain(|item| item.id != id);
    }
    Ok(())
}
