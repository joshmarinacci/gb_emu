//! Plays samples through SDL, and keeps the emulator running at real speed.

use crate::apu::CPU_HZ;
use sdl2::audio::{AudioCallback, AudioDevice, AudioSpecDesired};
use sdl2::Sdl;
use std::collections::VecDeque;
use std::sync::{Arc, Condvar, Mutex};
use std::thread;
use std::time::{Duration, Instant};

pub const SAMPLE_RATE: u32 = 48_000;

// 60ms of left and right samples. More is safer against gaps but adds delay.
const MAX_QUEUED: usize = (SAMPLE_RATE as usize * 60 / 1000) * 2;

struct SampleQueue {
    samples: Mutex<VecDeque<f32>>,
    drained: Condvar,
}

pub struct Player {
    queue: Arc<SampleQueue>,
}

impl AudioCallback for Player {
    type Channel = f32;

    fn callback(&mut self, out: &mut [f32]) {
        let mut samples = self.queue.samples.lock().unwrap();
        for value in out.iter_mut() {
            // play silence if the emulator is paused or can't keep up
            *value = samples.pop_front().unwrap_or(0.0);
        }
        self.queue.drained.notify_one();
    }
}

/// Holds the emulator to real speed.
pub enum Pacer {
    /// Wait for the sound card to use up the samples it has.
    Audio(AudioSink),
    /// Wait for the system clock.
    Clock(ClockPacer),
}

impl Pacer {
    pub fn plays_audio(&self) -> bool {
        match self {
            Pacer::Audio(_) => true,
            Pacer::Clock(_) => false,
        }
    }
}

/// Where the emulator thread sends its samples.
pub struct AudioSink {
    queue: Arc<SampleQueue>,
}

impl AudioSink {
    /// Queue samples for playing. Blocks while the queue is full.
    pub fn push(&self, new_samples: Vec<f32>) {
        let samples = self.queue.samples.lock().unwrap();
        let (mut samples, timeout) = self
            .queue
            .drained
            .wait_timeout_while(samples, Duration::from_millis(250), |s| s.len() >= MAX_QUEUED)
            .unwrap();
        // drop the samples instead of hanging if the sound device has stopped
        if !timeout.timed_out() {
            samples.extend(new_samples);
        }
    }
}

pub struct ClockPacer {
    start_time: Instant,
    start_clock: u64,
}

impl ClockPacer {
    pub fn new() -> ClockPacer {
        ClockPacer { start_time: Instant::now(), start_clock: 0 }
    }

    /// Sleep until real time catches up with the emulated clock.
    pub fn wait(&mut self, clock: u64) {
        let emulated = Duration::from_secs_f64((clock - self.start_clock) as f64 / CPU_HZ as f64);
        let real = self.start_time.elapsed();
        if emulated > real {
            let ahead = emulated - real;
            if ahead < Duration::from_millis(100) {
                thread::sleep(ahead);
                return;
            }
        } else if real - emulated < Duration::from_millis(100) {
            return;
        }
        // too far apart to catch up, such as after a pause in the debugger
        self.start_time = Instant::now();
        self.start_clock = clock;
    }
}

/// Open the sound device and start playing. Keep the returned device alive:
/// dropping it stops the sound.
pub fn start_playback(sdl: &Sdl) -> Result<(AudioDevice<Player>, AudioSink), String> {
    let queue = Arc::new(SampleQueue {
        samples: Mutex::new(VecDeque::new()),
        drained: Condvar::new(),
    });
    let spec = AudioSpecDesired {
        freq: Some(SAMPLE_RATE as i32),
        channels: Some(2),
        samples: Some(512),
    };
    let player = Player { queue: queue.clone() };
    let device = sdl.audio()?.open_playback(None, &spec, |_| player)?;
    device.resume();
    Ok((device, AudioSink { queue }))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sink_and_player() -> (AudioSink, Player) {
        let queue = Arc::new(SampleQueue {
            samples: Mutex::new(VecDeque::new()),
            drained: Condvar::new(),
        });
        (AudioSink { queue: queue.clone() }, Player { queue })
    }

    #[test]
    fn plays_queued_samples_then_silence() {
        let (sink, mut player) = sink_and_player();
        sink.push(vec![0.1, 0.2]);
        let mut out = [9.0; 4];
        player.callback(&mut out);
        assert_eq!(out, [0.1, 0.2, 0.0, 0.0]);
    }

    #[test]
    fn push_waits_for_room() {
        let (sink, mut player) = sink_and_player();
        sink.push(vec![0.5; MAX_QUEUED]);
        let reader = thread::spawn(move || {
            thread::sleep(Duration::from_millis(50));
            player.callback(&mut [0.0; 2]);
        });
        let start = Instant::now();
        sink.push(vec![0.5; 2]);
        assert!(start.elapsed() >= Duration::from_millis(40));
        reader.join().unwrap();
        assert_eq!(sink.queue.samples.lock().unwrap().len(), MAX_QUEUED);
    }

    #[test]
    fn push_does_not_hang_if_the_device_stops() {
        let (sink, _player) = sink_and_player();
        sink.push(vec![0.5; MAX_QUEUED]);
        sink.push(vec![0.5; 2]);
        assert_eq!(sink.queue.samples.lock().unwrap().len(), MAX_QUEUED);
    }

    #[test]
    fn clock_pacer_waits_for_real_time() {
        let mut pacer = ClockPacer::new();
        let start = Instant::now();
        for n in 1..=10 {
            pacer.wait(n * CPU_HZ as u64 / 100); // 10ms each
        }
        assert!(start.elapsed() >= Duration::from_millis(95));
    }
}
