//! The audio processing unit: two square wave channels, one wave table channel,
//! one noise channel, and the mixer. This only generates samples. Playing them
//! is up to the caller.

pub const CPU_HZ: u32 = 4_194_304;

// the sequencer that drives lengths, envelopes and the sweep runs at 512 Hz
const SEQUENCER_PERIOD: u32 = CPU_HZ / 512;
// the cpu only ever advances in multiples of 4 clock cycles
const STEP_CYCLES: u32 = 4;

const WAVE_RAM_START: u16 = 0xFF30;
const WAVE_RAM_END: u16 = 0xFF3F;

const DUTY_PATTERNS: [[u8; 8]; 4] = [
    [0, 0, 0, 0, 0, 0, 0, 1], // 12.5%
    [1, 0, 0, 0, 0, 0, 0, 1], // 25%
    [1, 0, 0, 0, 0, 1, 1, 1], // 50%
    [0, 1, 1, 1, 1, 1, 1, 0], // 75%
];

const NOISE_DIVISORS: [u32; 8] = [8, 16, 32, 48, 64, 80, 96, 112];

// bits that always read back as 1, for 0xFF10 to 0xFF26
const READ_MASKS: [u8; 0x17] = [
    0x80, 0x3F, 0x00, 0xFF, 0xBF, // NR10 - NR14
    0xFF, 0x3F, 0x00, 0xFF, 0xBF, // unused, NR21 - NR24
    0x7F, 0xFF, 0x9F, 0xFF, 0xBF, // NR30 - NR34
    0xFF, 0xFF, 0x00, 0x00, 0xBF, // unused, NR41 - NR44
    0x00, 0x00, 0x70, // NR50 - NR52
];

/// Turns a channel off after a set time.
#[derive(Default)]
struct Length {
    counter: u16,
    enabled: bool,
}

impl Length {
    /// Returns true when the channel should turn off.
    fn clock(&mut self) -> bool {
        if self.enabled && self.counter > 0 {
            self.counter -= 1;
            return self.counter == 0;
        }
        false
    }
    fn trigger(&mut self, max: u16) {
        if self.counter == 0 {
            self.counter = max;
        }
    }
}

/// Fades the volume up or down over time.
#[derive(Default)]
struct Envelope {
    initial: u8,
    increase: bool,
    period: u8,
    timer: u8,
    volume: u8,
}

impl Envelope {
    fn set(&mut self, val: u8) {
        self.initial = val >> 4;
        self.increase = val & 0x08 != 0;
        self.period = val & 0x07;
    }
    fn dac_enabled(&self) -> bool {
        self.initial > 0 || self.increase
    }
    fn trigger(&mut self) {
        self.volume = self.initial;
        self.timer = self.period;
    }
    fn clock(&mut self) {
        if self.period == 0 {
            return;
        }
        self.timer = self.timer.saturating_sub(1);
        if self.timer == 0 {
            self.timer = self.period;
            if self.increase && self.volume < 15 {
                self.volume += 1;
            } else if !self.increase && self.volume > 0 {
                self.volume -= 1;
            }
        }
    }
}

/// Slides the pitch of channel 1.
#[derive(Default)]
struct Sweep {
    period: u8,
    negate: bool,
    shift: u8,
    timer: u8,
    enabled: bool,
    shadow: u16,
}

impl Sweep {
    fn set(&mut self, val: u8) {
        self.period = (val >> 4) & 0x07;
        self.negate = val & 0x08 != 0;
        self.shift = val & 0x07;
    }
    fn reload_timer(&mut self) {
        self.timer = if self.period == 0 { 8 } else { self.period };
    }
    /// The next frequency, or None if it is too high to play.
    fn next_frequency(&self) -> Option<u16> {
        let delta = self.shadow >> self.shift;
        let next = if self.negate {
            self.shadow - delta
        } else {
            self.shadow + delta
        };
        if next > 2047 {
            None
        } else {
            Some(next)
        }
    }
}

#[derive(Default)]
struct Square {
    active: bool,
    length: Length,
    envelope: Envelope,
    sweep: Sweep, // only used by channel 1
    duty: u8,
    frequency: u16,
    timer: u32,
    position: usize,
}

impl Square {
    fn period(&self) -> u32 {
        (2048 - self.frequency as u32) * 4
    }
    fn step(&mut self) {
        if self.timer <= STEP_CYCLES {
            self.timer += self.period();
            self.position = (self.position + 1) % 8;
        }
        self.timer -= STEP_CYCLES;
    }
    fn trigger(&mut self) {
        self.active = self.envelope.dac_enabled();
        self.length.trigger(64);
        self.envelope.trigger();
        self.timer = self.period();

        self.sweep.shadow = self.frequency;
        self.sweep.reload_timer();
        self.sweep.enabled = self.sweep.period > 0 || self.sweep.shift > 0;
        if self.sweep.shift > 0 && self.sweep.next_frequency().is_none() {
            self.active = false;
        }
    }
    fn clock_sweep(&mut self) {
        self.sweep.timer = self.sweep.timer.saturating_sub(1);
        if self.sweep.timer > 0 {
            return;
        }
        self.sweep.reload_timer();
        if !self.sweep.enabled || self.sweep.period == 0 {
            return;
        }
        match self.sweep.next_frequency() {
            None => self.active = false,
            Some(next) => {
                if self.sweep.shift > 0 {
                    self.frequency = next;
                    self.sweep.shadow = next;
                    // the hardware checks a second time with the new value
                    if self.sweep.next_frequency().is_none() {
                        self.active = false;
                    }
                }
            }
        }
    }
    fn output(&self) -> f32 {
        let level = if self.active {
            DUTY_PATTERNS[self.duty as usize][self.position] * self.envelope.volume
        } else {
            0
        };
        dac(self.envelope.dac_enabled(), level)
    }
}

#[derive(Default)]
struct Wave {
    active: bool,
    dac_enabled: bool,
    length: Length,
    volume_code: u8,
    frequency: u16,
    timer: u32,
    position: usize,
    ram: [u8; 16],
}

impl Wave {
    fn period(&self) -> u32 {
        (2048 - self.frequency as u32) * 2
    }
    fn step(&mut self) {
        // the highest frequency moves two samples per step
        while self.timer <= STEP_CYCLES {
            self.timer += self.period();
            self.position = (self.position + 1) % 32;
        }
        self.timer -= STEP_CYCLES;
    }
    fn trigger(&mut self) {
        self.active = self.dac_enabled;
        self.length.trigger(256);
        self.timer = self.period();
        self.position = 0;
    }
    fn output(&self) -> f32 {
        let level = if self.active {
            let byte = self.ram[self.position / 2];
            let sample = if self.position % 2 == 0 { byte >> 4 } else { byte & 0x0F };
            match self.volume_code {
                0 => 0,
                code => sample >> (code - 1),
            }
        } else {
            0
        };
        dac(self.dac_enabled, level)
    }
}

#[derive(Default)]
struct Noise {
    active: bool,
    length: Length,
    envelope: Envelope,
    shift: u8,
    short_mode: bool,
    divisor_code: u8,
    timer: u32,
    lfsr: u16,
}

impl Noise {
    fn period(&self) -> u32 {
        NOISE_DIVISORS[self.divisor_code as usize] << self.shift
    }
    fn step(&mut self) {
        // the two highest shift values stop the channel's clock
        if self.shift >= 14 {
            return;
        }
        if self.timer <= STEP_CYCLES {
            self.timer += self.period();
            let bit = (self.lfsr ^ (self.lfsr >> 1)) & 1;
            self.lfsr = (self.lfsr >> 1) | (bit << 14);
            if self.short_mode {
                self.lfsr = (self.lfsr & !(1 << 6)) | (bit << 6);
            }
        }
        self.timer -= STEP_CYCLES;
    }
    fn trigger(&mut self) {
        self.active = self.envelope.dac_enabled();
        self.length.trigger(64);
        self.envelope.trigger();
        self.timer = self.period();
        self.lfsr = 0x7FFF;
    }
    fn output(&self) -> f32 {
        let level = if self.active && self.lfsr & 1 == 0 {
            self.envelope.volume
        } else {
            0
        };
        dac(self.envelope.dac_enabled(), level)
    }
}

/// Converts a 4 bit level to -1.0 to 1.0. A disabled DAC outputs silence.
fn dac(enabled: bool, level: u8) -> f32 {
    if enabled {
        level as f32 / 7.5 - 1.0
    } else {
        0.0
    }
}

/// Removes the constant offset the DACs add, like the capacitor in the real hardware.
#[derive(Default)]
struct HighPass {
    capacitor: f32,
}

impl HighPass {
    fn apply(&mut self, input: f32, charge: f32) -> f32 {
        let output = input - self.capacitor;
        self.capacitor = input - output * charge;
        output
    }
}

/// Averages the channel output down to the output sample rate.
struct Mixer {
    sample_rate: u32,
    charge: f32,
    phase: u32,
    left: f32,
    right: f32,
    count: u32,
    left_filter: HighPass,
    right_filter: HighPass,
    samples: Vec<f32>,
}

impl Mixer {
    fn new(sample_rate: u32) -> Mixer {
        Mixer {
            sample_rate,
            charge: 0.999958_f32.powf(CPU_HZ as f32 / sample_rate as f32),
            phase: 0,
            left: 0.0,
            right: 0.0,
            count: 0,
            left_filter: HighPass::default(),
            right_filter: HighPass::default(),
            samples: vec![],
        }
    }
    fn push(&mut self, left: f32, right: f32) {
        self.left += left;
        self.right += right;
        self.count += 1;
        // keep the remainder so that the pitch doesn't drift
        self.phase += STEP_CYCLES * self.sample_rate;
        if self.phase >= CPU_HZ {
            self.phase -= CPU_HZ;
            let count = self.count as f32;
            let left = self.left_filter.apply(self.left / count, self.charge);
            let right = self.right_filter.apply(self.right / count, self.charge);
            self.samples.push(left.clamp(-1.0, 1.0));
            self.samples.push(right.clamp(-1.0, 1.0));
            self.left = 0.0;
            self.right = 0.0;
            self.count = 0;
        }
    }
}

pub struct Apu {
    enabled: bool,
    square1: Square,
    square2: Square,
    wave: Wave,
    noise: Noise,
    // the last value written to each register from 0xFF10 to 0xFF26
    registers: [u8; 0x17],
    sequencer_timer: u32,
    sequencer_step: u8,
    mixer: Option<Mixer>,
}

impl Apu {
    pub(crate) fn init() -> Apu {
        let mut apu = Apu {
            enabled: true,
            square1: Square::default(),
            square2: Square::default(),
            wave: Wave::default(),
            noise: Noise::default(),
            registers: [0; 0x17],
            sequencer_timer: 0,
            sequencer_step: 0,
            mixer: None,
        };
        // the boot rom leaves the sound on at full volume
        apu.write(0xFF24, 0x77);
        apu.write(0xFF25, 0xF3);
        apu
    }

    pub(crate) fn handles_address(addr: u16) -> bool {
        (0xFF10..=WAVE_RAM_END).contains(&addr)
    }

    /// Start generating samples. Until this is called none are produced.
    pub fn enable_output(&mut self, sample_rate: u32) {
        self.mixer = Some(Mixer::new(sample_rate));
    }

    /// Remove and return the samples generated so far, as left and right pairs.
    pub fn take_samples(&mut self) -> Vec<f32> {
        match &mut self.mixer {
            Some(mixer) => std::mem::take(&mut mixer.samples),
            None => vec![],
        }
    }

    /// The number of left and right pairs waiting to be taken.
    pub fn pending_frames(&self) -> usize {
        self.mixer.as_ref().map_or(0, |mixer| mixer.samples.len() / 2)
    }

    pub(crate) fn read(&self, addr: u16) -> u8 {
        match addr {
            0xFF26 => {
                (self.enabled as u8) << 7
                    | 0x70
                    | (self.noise.active as u8) << 3
                    | (self.wave.active as u8) << 2
                    | (self.square2.active as u8) << 1
                    | (self.square1.active as u8)
            }
            0xFF10..=0xFF25 => {
                let n = (addr - 0xFF10) as usize;
                self.registers[n] | READ_MASKS[n]
            }
            WAVE_RAM_START..=WAVE_RAM_END => self.wave.ram[(addr - WAVE_RAM_START) as usize],
            _ => 0xFF,
        }
    }

    pub(crate) fn write(&mut self, addr: u16, val: u8) {
        if let WAVE_RAM_START..=WAVE_RAM_END = addr {
            self.wave.ram[(addr - WAVE_RAM_START) as usize] = val;
            return;
        }
        if addr == 0xFF26 {
            self.set_enabled(val & 0x80 != 0);
            return;
        }
        // everything else is read only while the sound is off
        if !self.enabled || addr > 0xFF26 {
            return;
        }
        self.registers[(addr - 0xFF10) as usize] = val;

        match addr {
            0xFF10 => self.square1.sweep.set(val),
            0xFF11 => write_duty(&mut self.square1, val),
            0xFF12 => write_envelope(&mut self.square1, val),
            0xFF13 => write_frequency_low(&mut self.square1.frequency, val),
            0xFF14 => {
                write_frequency_high(&mut self.square1.frequency, val);
                self.square1.length.enabled = val & 0x40 != 0;
                if val & 0x80 != 0 {
                    self.square1.trigger();
                }
            }

            0xFF16 => write_duty(&mut self.square2, val),
            0xFF17 => write_envelope(&mut self.square2, val),
            0xFF18 => write_frequency_low(&mut self.square2.frequency, val),
            0xFF19 => {
                write_frequency_high(&mut self.square2.frequency, val);
                self.square2.length.enabled = val & 0x40 != 0;
                if val & 0x80 != 0 {
                    self.square2.trigger();
                }
            }

            0xFF1A => {
                self.wave.dac_enabled = val & 0x80 != 0;
                if !self.wave.dac_enabled {
                    self.wave.active = false;
                }
            }
            0xFF1B => self.wave.length.counter = 256 - val as u16,
            0xFF1C => self.wave.volume_code = (val >> 5) & 0x03,
            0xFF1D => write_frequency_low(&mut self.wave.frequency, val),
            0xFF1E => {
                write_frequency_high(&mut self.wave.frequency, val);
                self.wave.length.enabled = val & 0x40 != 0;
                if val & 0x80 != 0 {
                    self.wave.trigger();
                }
            }

            0xFF20 => self.noise.length.counter = 64 - (val & 0x3F) as u16,
            0xFF21 => {
                self.noise.envelope.set(val);
                if !self.noise.envelope.dac_enabled() {
                    self.noise.active = false;
                }
            }
            0xFF22 => {
                self.noise.shift = val >> 4;
                self.noise.short_mode = val & 0x08 != 0;
                self.noise.divisor_code = val & 0x07;
            }
            0xFF23 => {
                self.noise.length.enabled = val & 0x40 != 0;
                if val & 0x80 != 0 {
                    self.noise.trigger();
                }
            }
            // volume and panning are read straight from the registers when mixing
            _ => {}
        }
    }

    fn set_enabled(&mut self, enabled: bool) {
        if self.enabled && !enabled {
            // turning the sound off clears everything except the wave ram
            let ram = self.wave.ram;
            self.square1 = Square::default();
            self.square2 = Square::default();
            self.wave = Wave { ram, ..Wave::default() };
            self.noise = Noise::default();
            self.registers = [0; 0x17];
        }
        if !self.enabled && enabled {
            self.sequencer_step = 0;
        }
        self.enabled = enabled;
    }

    /// Advance by this many clock cycles.
    pub(crate) fn tick(&mut self, cycles: u16) {
        for _ in 0..(cycles as u32 / STEP_CYCLES) {
            if self.enabled {
                self.sequencer_timer += STEP_CYCLES;
                if self.sequencer_timer >= SEQUENCER_PERIOD {
                    self.sequencer_timer -= SEQUENCER_PERIOD;
                    self.step_sequencer();
                }
                self.square1.step();
                self.square2.step();
                self.wave.step();
                self.noise.step();
            }
            if self.mixer.is_some() {
                let (left, right) = self.mix();
                if let Some(mixer) = &mut self.mixer {
                    mixer.push(left, right);
                }
            }
        }
    }

    fn step_sequencer(&mut self) {
        if self.sequencer_step % 2 == 0 {
            if self.square1.length.clock() {
                self.square1.active = false;
            }
            if self.square2.length.clock() {
                self.square2.active = false;
            }
            if self.wave.length.clock() {
                self.wave.active = false;
            }
            if self.noise.length.clock() {
                self.noise.active = false;
            }
        }
        if self.sequencer_step == 2 || self.sequencer_step == 6 {
            self.square1.clock_sweep();
        }
        if self.sequencer_step == 7 {
            self.square1.envelope.clock();
            self.square2.envelope.clock();
            self.noise.envelope.clock();
        }
        self.sequencer_step = (self.sequencer_step + 1) % 8;
    }

    fn mix(&self) -> (f32, f32) {
        let volume = self.registers[0x14]; // NR50
        let panning = self.registers[0x15]; // NR51
        let outputs = [
            self.square1.output(),
            self.square2.output(),
            self.wave.output(),
            self.noise.output(),
        ];
        let mut left = 0.0;
        let mut right = 0.0;
        for (n, output) in outputs.iter().enumerate() {
            if panning & (0x10 << n) != 0 {
                left += output;
            }
            if panning & (0x01 << n) != 0 {
                right += output;
            }
        }
        let left_volume = ((volume >> 4) & 0x07) + 1;
        let right_volume = (volume & 0x07) + 1;
        // four channels at eight volume levels
        (left * left_volume as f32 / 32.0, right * right_volume as f32 / 32.0)
    }
}

fn write_duty(square: &mut Square, val: u8) {
    square.duty = val >> 6;
    square.length.counter = 64 - (val & 0x3F) as u16;
}

fn write_envelope(square: &mut Square, val: u8) {
    square.envelope.set(val);
    if !square.envelope.dac_enabled() {
        square.active = false;
    }
}

fn write_frequency_low(frequency: &mut u16, val: u8) {
    *frequency = (*frequency & 0x0700) | val as u16;
}

fn write_frequency_high(frequency: &mut u16, val: u8) {
    *frequency = (*frequency & 0x00FF) | ((val as u16 & 0x07) << 8);
}

#[cfg(test)]
mod tests {
    use super::*;

    const RATE: u32 = 48_000;

    fn run(apu: &mut Apu, cycles: u32) {
        for _ in 0..(cycles / STEP_CYCLES) {
            apu.tick(STEP_CYCLES as u16);
        }
    }

    fn apu_with_output() -> Apu {
        let mut apu = Apu::init();
        apu.enable_output(RATE);
        apu.write(0xFF25, 0xFF); // every channel on both sides
        apu
    }

    fn left(samples: &[f32]) -> Vec<f32> {
        samples.chunks(2).map(|pair| pair[0]).collect()
    }

    fn rising_edges(samples: &[f32]) -> usize {
        samples.windows(2).filter(|w| w[0] <= 0.0 && w[1] > 0.0).count()
    }

    fn peak(samples: &[f32]) -> f32 {
        samples.iter().fold(0.0, |max, s| s.abs().max(max))
    }

    fn assert_near(actual: usize, expected: usize) {
        assert!(actual.abs_diff(expected) <= 2, "{} is not close to {}", actual, expected);
    }

    #[test]
    fn makes_one_second_of_samples_per_second() {
        let mut apu = apu_with_output();
        run(&mut apu, CPU_HZ);
        assert_eq!(apu.pending_frames(), RATE as usize);
        assert_eq!(apu.take_samples().len(), RATE as usize * 2);
        assert_eq!(apu.pending_frames(), 0);
    }

    #[test]
    fn square_channels_play_the_right_pitch() {
        for base in [0xFF10, 0xFF15] {
            let mut apu = apu_with_output();
            apu.write(base + 1, 0x80); // 50% duty
            apu.write(base + 2, 0xF0); // full volume, no fade
            // 131072 / (2048 - 1750) = 440 Hz
            apu.write(base + 3, (1750 & 0xFF) as u8);
            apu.write(base + 4, 0x80 | (1750 >> 8) as u8);
            run(&mut apu, CPU_HZ);
            assert_near(rising_edges(&left(&apu.take_samples())), 440);
        }
    }

    #[test]
    fn wave_channel_plays_the_right_pitch() {
        let mut apu = apu_with_output();
        for n in 0..16 {
            apu.write(0xFF30 + n, if n < 8 { 0xFF } else { 0x00 });
        }
        apu.write(0xFF1A, 0x80);
        apu.write(0xFF1C, 0x20); // full volume
        // 65536 / (2048 - 1750) = 220 Hz
        apu.write(0xFF1D, (1750 & 0xFF) as u8);
        apu.write(0xFF1E, 0x80 | (1750 >> 8) as u8);
        run(&mut apu, CPU_HZ);
        assert_near(rising_edges(&left(&apu.take_samples())), 220);
    }

    #[test]
    fn noise_sequence_lengths() {
        for (mode, expected) in [(0x00, 32767), (0x08, 127)] {
            let mut apu = Apu::init();
            apu.write(0xFF21, 0xF0);
            apu.write(0xFF22, mode); // advances every 8 cycles
            apu.write(0xFF23, 0x80);
            run(&mut apu, 8 * 200); // let short mode settle into its loop
            let start = apu.noise.lfsr;
            let mut length = 0;
            loop {
                run(&mut apu, 8);
                length += 1;
                if apu.noise.lfsr == start {
                    break;
                }
                assert!(length < 40_000);
            }
            assert_eq!(length, expected);
        }
    }

    #[test]
    fn length_turns_the_channel_off() {
        let mut apu = Apu::init();
        apu.write(0xFF12, 0xF0);
        apu.write(0xFF11, 62); // 2 ticks of 1/256 second
        apu.write(0xFF14, 0xC0);
        assert_eq!(apu.read(0xFF26), 0xF1);
        run(&mut apu, SEQUENCER_PERIOD * 4);
        assert_eq!(apu.read(0xFF26), 0xF0);
    }

    #[test]
    fn envelope_fades_out() {
        let mut apu = Apu::init();
        apu.write(0xFF17, 0xF1); // full volume, down one step every 1/64 second
        apu.write(0xFF19, 0x80);
        assert_eq!(apu.square2.envelope.volume, 15);
        run(&mut apu, CPU_HZ / 64 * 5);
        assert_eq!(apu.square2.envelope.volume, 10);
        run(&mut apu, CPU_HZ / 4);
        assert_eq!(apu.square2.envelope.volume, 0);
    }

    #[test]
    fn sweep_raises_the_pitch_then_stops() {
        let mut apu = Apu::init();
        apu.write(0xFF10, 0x11); // every 1/128 second, add half
        apu.write(0xFF12, 0xF0);
        apu.write(0xFF13, 0x00);
        apu.write(0xFF14, 0x84); // 0x400
        run(&mut apu, CPU_HZ / 128);
        assert_eq!(apu.square1.frequency, 0x600);
        // the next step would be 0x900, which is past the limit
        assert!(!apu.square1.active);
    }

    #[test]
    fn panning_and_silence() {
        let mut apu = apu_with_output();
        apu.write(0xFF25, 0x20); // channel 2 on the left only
        apu.write(0xFF16, 0x80);
        apu.write(0xFF17, 0xF0);
        apu.write(0xFF19, 0x87);
        run(&mut apu, CPU_HZ / 10);
        let samples = apu.take_samples();
        let right: Vec<f32> = samples.chunks(2).map(|pair| pair[1]).collect();
        assert!(peak(&left(&samples)) > 0.1);
        assert_eq!(peak(&right), 0.0);
    }

    #[test]
    fn powering_off_clears_registers_but_not_wave_ram() {
        let mut apu = Apu::init();
        apu.write(0xFF30, 0xAB);
        apu.write(0xFF12, 0xF3);
        apu.write(0xFF14, 0x80);
        apu.write(0xFF26, 0x00);
        assert_eq!(apu.read(0xFF26), 0x70);
        assert_eq!(apu.read(0xFF12), 0x00);
        assert_eq!(apu.read(0xFF30), 0xAB);
        // writes are ignored until it is turned back on
        apu.write(0xFF12, 0xF3);
        assert_eq!(apu.read(0xFF12), 0x00);
        apu.write(0xFF26, 0x80);
        apu.write(0xFF12, 0xF3);
        assert_eq!(apu.read(0xFF12), 0xF3);
    }
}
