use std::ops::Index;
use std::ops::IndexMut;

use serde::Deserialize;
use serde::Serialize;
use serde_with::serde_as;
use tracing::info;
use tracing::trace;

use super::io::BgPaletteIndex;
use super::io::ObjPaletteIndex;

pub mod dma;
mod tile_index;

pub use tile_index::*;

/// This wrapper type is used to communicate that the VRAM should be indexed into when indexing into VRam.
/// Since there is state that determines what gets indexed into, this type is used rather than
/// making the field `pub(crate)`/`pub(super)`.
pub(super) struct CpuVramIndex(pub bool, pub u16);

/// This wrapper type is used to communicate that the OAM should be indexed into when indexing into VRam.
/// Since there is state that determines what gets indexed into, this type is used rather than
/// making the field `pub(crate)`/`pub(super)`.
pub(super) struct CpuOamIndex(pub u16);

#[repr(u8)]
#[cfg_attr(test, derive(strum_macros::EnumIter))]
#[derive(
    Debug,
    Default,
    Clone,
    Copy,
    Hash,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    derive_more::IsVariant,
    Serialize,
    Deserialize,
)]
pub enum PpuMode {
    /// Also refered to as "Mode 2" in the pandocs.
    #[default]
    OamScan = 2,
    /// Also refered to as "Mode 3" in the pandocs.
    Drawing = 3,
    /// Also refered to as "Mode 0" in the pandocs.
    HBlank = 0,
    /// Also refered to as "Mode 1" in the pandocs.
    VBlank = 1,
}

#[serde_as]
#[derive(Debug, Clone, Hash, PartialEq, Eq, Serialize, Deserialize)]
pub struct VRam {
    /// The main video RAM. Accessible through the address range 0x8000 through 0x9FFF.
    #[serde(serialize_with = "crate::utils::serialize_slices_as_one")]
    #[serde(deserialize_with = "crate::utils::deserialize_slices_as_one")]
    pub vram: [[u8; 0x2000]; 2],
    /// The Object Attribute Map. Accessible through the address range 0xFE00 through 0xFE9F
    #[serde_as(as = "serde_with::Bytes")]
    pub oam: [u8; 0xA0],
    /// The status that the PPU is currently in. This mode is set when the PPU is ticked and
    /// determines how the VRAM and OAM are indexed into.
    pub status: PpuMode,
    /// Because we need to return a reference to some byte when indexing but the state of the PPU
    /// might restrict reads/write, this byte is used in those cases.
    dead_byte: u8,
}

impl Default for VRam {
    fn default() -> Self {
        Self {
            vram: [[0; 0x2000]; 2],
            oam: [0; 0xA0],
            status: Default::default(),
            dead_byte: Default::default(),
        }
    }
}

impl VRam {
    pub(super) fn new() -> Self {
        Self {
            vram: [[0; 0x2000]; 2],
            oam: [0; 0xA0],
            status: PpuMode::default(),
            dead_byte: 0xFF,
        }
    }

    pub(crate) fn inc_status(&mut self, other: PpuMode) {
        self.status = std::cmp::max(self.status, other);
    }

    pub(crate) fn reset_status(&mut self) {
        self.status = PpuMode::default();
    }
}

impl Index<CpuVramIndex> for VRam {
    type Output = u8;

    fn index(&self, CpuVramIndex(bank, index): CpuVramIndex) -> &Self::Output {
        if bank {
            &self.vram[1][index as usize - 0x8000]
        } else {
            &self.vram[0][index as usize - 0x8000]
        }
    }
}

impl IndexMut<CpuVramIndex> for VRam {
    fn index_mut(&mut self, CpuVramIndex(bank, index): CpuVramIndex) -> &mut Self::Output {
        if bank {
            &mut self.vram[1][index as usize - 0x8000]
        } else {
            &mut self.vram[0][index as usize - 0x8000]
        }
    }
}

impl Index<CpuOamIndex> for VRam {
    type Output = u8;

    fn index(&self, CpuOamIndex(index): CpuOamIndex) -> &Self::Output {
        trace!("Indexing into OAM @ 0x{index:0>4X}");
        &self.oam[index as usize - 0xFE00]
    }
}

impl IndexMut<CpuOamIndex> for VRam {
    fn index_mut(&mut self, CpuOamIndex(index): CpuOamIndex) -> &mut Self::Output {
        trace!("Mutably indexing into OAM @ 0x{index:0>4X}");
        &mut self.oam[index as usize - 0xFE00]
    }
}
