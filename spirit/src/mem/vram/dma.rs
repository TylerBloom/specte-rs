use serde::Deserialize;
use serde::Serialize;

use crate::cpu::check_bit_const;
use crate::instruction::Instruction;
use crate::instruction::TransferKind;
use crate::mem::vram::PpuMode;

#[derive(Debug, Clone, Hash, PartialEq, Eq, Serialize, Deserialize)]
pub(crate) struct VramDma {
    src_hi: u8,
    src_lo: u8,
    dest_hi: u8,
    dest_lo: u8,
    trigger: u8,
    state: Option<TransferState>,
    /// While an HBlank transfer is happening, only one 16-byte chunk is transferred per HBlank.
    /// To prevent transferring more than once per line, the LY of the current line is noted once
    /// the transfer is completed. Once the entire transfer is done, the field is set to `None`.
    last_ly_transfer: Option<u8>,
}

impl Default for VramDma {
    fn default() -> Self {
        Self {
            src_hi: 0,
            src_lo: 0,
            dest_hi: 0,
            dest_lo: 0,
            // FF55 powers up as 0xFF. Bit 7 reads as 1 to signal that no transfer is active,
            // and 0xFF is also the value that signals a completed transfer.
            trigger: 0xFF,
            state: None,
            last_ly_transfer: None,
        }
    }
}

#[derive(Debug, Clone, Hash, PartialEq, Eq, Serialize, Deserialize)]
struct TransferState {
    src: u16,
    dest: u16,
    length: u8,
    kind: TransferKind,
}

impl VramDma {
    pub fn new() -> Self {
        Default::default()
    }

    pub fn read_byte(&self, index: u16) -> u8 {
        if index == 0xFF55 {
            self.state
                .as_ref()
                .map(|state| state.length.wrapping_sub(1))
                .unwrap_or(self.trigger)
        } else {
            0xFF
        }
    }

    pub fn write_byte(&mut self, index: u16, value: u8) {
        match index {
            0xFF51 => self.src_hi = value,
            0xFF52 => self.src_lo = value,
            0xFF53 => self.dest_hi = value,
            0xFF54 => self.dest_lo = value,
            0xFF55 => self.trigger(value),
            index => unreachable!("Called VramDma::write_byte with addr 0x{index:0>4X}"),
        }
    }

    /// This affects the value in the trigger register and potentially starts or stops a transfer.
    ///
    /// A stop only occurs if there is an active HBlank transfer happening. If this is the case,
    /// the trigger register will contain the number of "blocks" left to transfer but with the top
    /// bit set.
    ///
    /// Otherwise, this triggers a new transfer to occur.
    pub fn trigger(&mut self, value: u8) {
        tracing::info!("Writing to VRAM DMA transfer");
        let kind = if check_bit_const::<7>(value) {
            TransferKind::HBlank
        } else {
            TransferKind::Direct
        };

        match &self.state {
            Some(state) if !check_bit_const::<7>(value) => {
                tracing::info!("Cancelling HBlank VRAM DMA transfer");
                self.trigger = 0x80 | state.length.wrapping_sub(1);
                self.state = None;
                self.last_ly_transfer = None;
            }
            _ => {
                let dest_hi = 0x80 | (0x1F & self.dest_hi);
                let state = TransferState {
                    src: u16::from_be_bytes([self.src_hi, 0xF0 & self.src_lo]),
                    dest: u16::from_be_bytes([dest_hi, 0xF0 & self.dest_lo]),
                    // The low 7 bits hold the transfer length divided by 0x10, minus 1, so
                    // values 0x00..=0x7F describe 1..=128 blocks (0x10..=0x800 bytes).
                    length: (0x7F & value) + 1,
                    kind,
                };
                self.state = Some(state);
                self.last_ly_transfer = None;
            }
        }
    }

    /// Returns the next pair of addresses to transfer data from and into, respectively. These
    /// addresses represent an entire tile's worth data that needs to be transferred, not just a
    /// byte.
    pub fn next_addrs(&mut self) -> Option<(u16, u16)> {
        let state = self.state.as_mut()?;
        if state.length == 0 {
            self.state = None;
            self.last_ly_transfer = None;
            self.trigger = 0xFF;
            return None;
        }
        let src = state.src;
        let dest = state.dest;
        state.src += 0x10;
        state.dest += 0x10;
        // The dest addr must always be in VRAM. If we are at A000, the takes us back to 8000
        state.dest &= 0x1FFF;
        state.dest |= 0x8000;
        state.length -= 1;
        Some((src, dest))
    }

    pub fn mark_line_transferred(&mut self, ly: u8) {
        self.last_ly_transfer = Some(ly)
    }

    pub fn get_op(&self, ly: u8, mode: PpuMode) -> Option<Instruction> {
        let kind = self.state.as_ref()?.kind;
        match kind {
            TransferKind::Direct => Some(Instruction::Transfer(kind)),
            TransferKind::HBlank => (ly < 144
                && matches!(mode, PpuMode::HBlank)
                && self.last_ly_transfer.is_none_or(|last_ly| last_ly != ly))
            .then_some(Instruction::Transfer(kind)),
        }
    }
}

#[cfg(test)]
mod tests {
    use strum::IntoEnumIterator;

    use super::VramDma;
    use crate::cpu::check_bit_const;
    use crate::instruction::Instruction;
    use crate::instruction::TransferKind;
    use crate::mem::vram::PpuMode;

    /// The source and destination registers (FF51-FF54) are all write-only. Reads should return
    /// 0xFF
    #[test]
    fn src_dest_write() {
        let mut dma = VramDma::default();
        assert_eq!(dma.read_byte(0xFF51), 0xFF);
        assert_eq!(dma.read_byte(0xFF52), 0xFF);
        assert_eq!(dma.read_byte(0xFF53), 0xFF);
        assert_eq!(dma.read_byte(0xFF54), 0xFF);
        // FF55 powers up as 0xFF: no transfer is active.
        assert_eq!(dma.read_byte(0xFF55), 0xFF);

        dma.write_byte(0xFF51, 0x80);
        assert_eq!(dma.read_byte(0xFF51), 0xFF);
        dma.write_byte(0xFF52, 0x80);
        assert_eq!(dma.read_byte(0xFF52), 0xFF);
        dma.write_byte(0xFF53, 0x80);
        assert_eq!(dma.read_byte(0xFF53), 0xFF);
        dma.write_byte(0xFF54, 0x80);
        assert_eq!(dma.read_byte(0xFF54), 0xFF);

        // Bit 7 set starts an HBlank transfer, and the low 7 bits (0 here) request a single
        // 0x10-byte block. While a transfer is active bit 7 reads back as 0, and the low bits
        // hold the number of blocks remaining minus one.
        dma.write_byte(0xFF55, 0x80);
        assert_eq!(dma.read_byte(0xFF55), 0x00);
    }

    /// Once triggered, the OAM produce a sequence of src/dest indices for reading and writing data
    /// from memory. This ensures that the sequence produces the correct indices in order.
    // TODO: Test that the bottom bits of the src and dest bytes are being ignored.
    // TODO: Test a range of src and dest addresses
    // TODO: Test a range of transfer lengths
    // TODO: Test both kind of transfer modes
    #[test]
    fn vram_dma_indexing() {
        let mut dma = VramDma::default();

        let [src_hi, src_lo] = 0x5000u16.to_be_bytes();
        dma.write_byte(0xFF51, src_hi);
        dma.write_byte(0xFF52, src_lo);

        let [dest_hi, dest_lo] = 0x8000u16.to_be_bytes();
        dma.write_byte(0xFF53, dest_hi);
        dma.write_byte(0xFF54, dest_lo);

        // Trigger. FF55 encodes the length as (bytes / 0x10) - 1, so to transfer `length`
        // blocks we write `length - 1`.
        let length = 0x10;
        dma.write_byte(0xFF55, length - 1);

        // Check that DMA is primed (read FF55 and check that get_op returns an op)
        let trigger_reg = dma.read_byte(0xFF55);
        assert_eq!(
            trigger_reg, 0x0F,
            "Trigger register should be 0x0F but was 0x{trigger_reg:0>2X}"
        );
        let op = dma.get_op(0, PpuMode::HBlank);
        assert!(
            matches!(op, Some(Instruction::Transfer(TransferKind::Direct))),
            "DMA should return a transfer instruction but returned {op:?}"
        );

        let mut expected_length = length - 1;
        // Check indices
        for i in 0u16..(length as u16) {
            let expected_src = 0x5000 + i * 0x10;
            let expected_dest = 0x8000 | (0x1FFF & (0x8000 + i * 0x10));
            println!("Src: {expected_src:0>4X}, Dest: 0x{expected_dest:0>4X}");

            let (src, dest) = dma.next_addrs().unwrap();
            assert_eq!(
                src, expected_src,
                "Source address should be 0x{expected_src:0>4X} but was 0x{src:0>4X}"
            );
            assert_eq!(
                dest, expected_dest,
                "Destination address should be 0x{expected_dest:0>4X} but was 0x{dest:0>4X}"
            );

            expected_length = expected_length.wrapping_sub(1);
            let length = dma.read_byte(0xFF55);
            assert_eq!(
                length, expected_length,
                "The length of the remaining transfer should be {expected_length} but was {length}"
            );
        }

        // Check that the DMA is completed
        assert!(dma.next_addrs().is_none());
        let length = dma.read_byte(0xFF55);
        assert_eq!(
            length, 0xFF,
            "Length read after completed transfer should be 0xFF but was 0x{length:0>2X}"
        );
    }

    /// If an HBlank transfer is active, it can be stopped by unsetting the topmost bit.
    #[test]
    fn vram_dma_halting() {
        let mut dma = VramDma::default();

        let [src_hi, src_lo] = 0x5000u16.to_be_bytes();
        dma.write_byte(0xFF51, src_hi);
        dma.write_byte(0xFF52, src_lo);

        let [dest_hi, dest_lo] = 0x8000u16.to_be_bytes();
        dma.write_byte(0xFF53, dest_hi);
        dma.write_byte(0xFF54, dest_lo);

        // Trigger a HBlank transfer
        let length = 0b1011_0000;
        dma.write_byte(0xFF55, length);

        // FF55 stores (blocks - 1), so the transfer is one block longer than the low 7 bits.
        let length = (0x7F & length) + 1;
        let diff = 10;
        for _ in 0..(length - diff) {
            dma.next_addrs().unwrap();
        }
        // Check that the transfer is running
        let trigger_reg = dma.read_byte(0xFF55);
        assert!(
            !check_bit_const::<7>(trigger_reg),
            "Trigger register's top bit should be unset, but is 0b{trigger_reg:0>8}"
        );

        // Cancel the transfer
        dma.write_byte(0xFF55, 0);
        let trigger_reg = dma.read_byte(0xFF55);
        println!("{trigger_reg:0>2X}");
        assert!(
            check_bit_const::<7>(trigger_reg),
            "Trigger register's top bit should be set, but is 0b{trigger_reg:0>8}"
        );
        let trigger_reg = 0x7F & trigger_reg;
        assert_eq!(
            trigger_reg,
            diff - 1,
            "Trigger register should contain the number of remaining 'blocks' ({}), but is {trigger_reg} (0x{trigger_reg:0>2X})",
            diff - 1
        );
    }

    /// In HBlank mode, transfers do not occur when the line's Y is more than 144. Similarly,
    /// transfers only occur during HBlank PPU mode
    #[test]
    fn hblank_transfer_pause() {
        fn mode_check(dma: &VramDma, ly: u8) {
            for mode in PpuMode::iter() {
                println!("Checking with LY={ly}, mode={mode:?}");
                let op = dma.get_op(ly, mode);
                if ly > 143 {
                    assert!(
                        op.is_none(),
                        "DMA should only occur while LY is between 0..=143, not when LY={ly}"
                    );
                } else if matches!(mode, PpuMode::HBlank) {
                    assert!(
                        matches!(op, Some(Instruction::Transfer(TransferKind::HBlank))),
                        "DMA should return a transfer instruction but returned {op:?}"
                    );
                } else {
                    assert!(
                        op.is_none(),
                        "DMA should only return a transfer instruction during an HBlank, not during a {mode:?}"
                    );
                }
            }
        }

        let mut dma = VramDma::default();

        let [src_hi, src_lo] = 0x5000u16.to_be_bytes();
        dma.write_byte(0xFF51, src_hi);
        dma.write_byte(0xFF52, src_lo);

        let [dest_hi, dest_lo] = 0x8000u16.to_be_bytes();
        dma.write_byte(0xFF53, dest_hi);
        dma.write_byte(0xFF54, dest_lo);

        // Trigger a HBlank transfer
        let length = 0b1011_0000;
        dma.write_byte(0xFF55, length);

        mode_check(&dma, 0);

        let mut expected_length = (0x7F & length) - 1;
        let mut i = 0;
        let mut ly = 100;
        while i < length {
            println!("Cycle {i}");
            mode_check(&dma, ly);
            if ly < 144 {
                i += 1;
            }
            ly += 1;
            ly %= 154;
        }
    }
}
