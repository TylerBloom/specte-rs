//! Contains types to help model the shifts in frames of reference while fetching data tiles from
//! the tile maps, OAM, and VRAM.
//!
//! When rendering, the PPU tracks the position of the pixel(s) that next need to be rendered on
//! screen and the position of sprites on screen. The logic for mapping that reference to the bytes
//! needed for rendering is the job of the index types in this module.

use std::ops::Index;

use super::VRam;
use crate::MemoryMap;
use crate::cpu::check_bit_const;

/// A type used to index an object inside of the Object Attribute Map. The inner value of the index
/// notes the object's position in the map and *not* the object's address in memory. This includes
/// the y pos, x pos, tile index, and attributes of the object. This type is only used by the PPU.
pub struct OamObjectIndex(pub u8);

impl Index<OamObjectIndex> for MemoryMap {
    type Output = [u8; 4];

    fn index(&self, OamObjectIndex(index): OamObjectIndex) -> &Self::Output {
        // There are only 40 objects in the OAM and this type indexes those object, not their
        // memory address.
        debug_assert!(index < 40);
        let index = 4 * index as usize;
        (&self.vram.oam[index..(index + 4)]).try_into().unwrap()
    }
}

pub struct ObjTileDataIndex(u8, bool);

impl ObjTileDataIndex {
    pub fn from_index_and_attrib(index: u8, attrs: u8) -> Self {
        Self(index, check_bit_const::<3>(attrs))
    }
}

impl Index<ObjTileDataIndex> for MemoryMap {
    /// We return a slice here because the object could be either 8x8 or 8x16, and this is
    /// determined by the state of a LCDC bit. It is the job of the PPU to check the length of the
    /// slice and handle it accordingly.
    type Output = [u8];

    fn index(&self, ObjTileDataIndex(index, bank): ObjTileDataIndex) -> &Self::Output {
        let size = check_bit_const::<2>(self.io.lcd_control);

        let bank = if bank {
            &self.vram.vram[1]
        } else {
            &self.vram.vram[0]
        };

        let start = 16 * (if size { index & !0b1 } else { index } as usize);
        let end = start + 16 + if size { 16 } else { 0 };

        &bank[start..end]
    }
}

struct TileMapIndex {
    x: u8,
    y: u8,
    use_second_map: bool,
}

impl Index<TileMapIndex> for VRam {
    type Output = u8;

    fn index(
        &self,
        TileMapIndex {
            x,
            y,
            use_second_map,
        }: TileMapIndex,
    ) -> &Self::Output {
        let base = if use_second_map { 0x1C00 } else { 0x1800 };
        let index = base + (y as usize * 32) + x as usize;

        &self.vram[0][index]
    }
}
struct TileAttribIndex {
    x: u8,
    y: u8,
    use_second_map: bool,
}

impl Index<TileAttribIndex> for VRam {
    type Output = u8;

    fn index(
        &self,
        TileAttribIndex {
            x,
            y,
            use_second_map,
        }: TileAttribIndex,
    ) -> &Self::Output {
        let base = if use_second_map { 0x1C00 } else { 0x1800 };
        let index = base + (y as usize * 32) + x as usize;

        &self.vram[1][index]
    }
}

/// Maps the position of a pixel on the screen to the position of a tile in the tile map for the
/// background. This takes into consideration the background's offset defined in SCY and SCX. If
/// the position + offset falls inside of a tile, it is rounded down. This happens when the offset
/// of the background isn't a multiple of 8.
pub struct BgTileMapIndex {
    x: u8,
    y: u8,
}

impl BgTileMapIndex {
    /// Maps the position of the given pixel on the screen the corresponding tile in the tile map.
    pub fn from_screen_position(x: u8, y: u8) -> Self {
        Self { x, y }
    }
}

impl Index<BgTileMapIndex> for MemoryMap {
    type Output = u8;

    fn index(&self, BgTileMapIndex { x, y }: BgTileMapIndex) -> &Self::Output {
        let (x, y) = screen_to_tile_map_translation(x, y, self);
        let use_second_map = check_bit_const::<3>(self.io.lcd_control);

        &self.vram[TileMapIndex {
            x,
            y,
            use_second_map,
        }]
    }
}

fn screen_to_tile_map_translation(x: u8, y: u8, mem: &MemoryMap) -> (u8, u8) {
    // If SCX is updated mid-scanline, then the bottom 3 bits are ignored
    let x_offset = if x == 0 {
        mem.io.bg_position.1
    } else {
        mem.io.bg_position.1 & 0xF8
    };

    let x = x.wrapping_add(x_offset) / 8;
    let y = y.wrapping_add(mem.io.bg_position.0) / 8;

    (x, y)
}

/// Maps the position of a pixel *in the window* to the position of a tile in the tile map for the
/// window.
pub struct WindowTileMapIndex {
    x: u8,
    y: u8,
}

impl WindowTileMapIndex {
    pub fn from_window_position(x: u8, y: u8) -> Self {
        Self { x, y }
    }
}

impl Index<WindowTileMapIndex> for MemoryMap {
    type Output = u8;

    fn index(&self, WindowTileMapIndex { x, y }: WindowTileMapIndex) -> &Self::Output {
        let x = x / 8;
        let y = y / 8;
        let use_second_map = check_bit_const::<6>(self.io.lcd_control);

        &self.vram[TileMapIndex {
            x,
            y,
            use_second_map,
        }]
    }
}

/// Similar to the `BgTileMapIndex` but indexes into the attributes map.
pub struct BgTileAttribIndex {
    x: u8,
    y: u8,
}

impl BgTileAttribIndex {
    pub fn from_screen_position(x: u8, y: u8) -> Self {
        Self { x, y }
    }
}

impl Index<BgTileAttribIndex> for MemoryMap {
    type Output = u8;

    fn index(&self, BgTileAttribIndex { x, y }: BgTileAttribIndex) -> &Self::Output {
        let (x, y) = screen_to_tile_map_translation(x, y, self);
        let use_second_map = check_bit_const::<3>(self.io.lcd_control);

        &self.vram[TileAttribIndex {
            x,
            y,
            use_second_map,
        }]
    }
}

pub struct WindowTileAttribIndex {
    x: u8,
    y: u8,
}

impl WindowTileAttribIndex {
    pub fn from_window_position(x: u8, y: u8) -> Self {
        Self { x, y }
    }
}

impl Index<WindowTileAttribIndex> for MemoryMap {
    type Output = u8;

    fn index(&self, WindowTileAttribIndex { x, y }: WindowTileAttribIndex) -> &Self::Output {
        let x = x / 8;
        let y = y / 8;
        let use_second_map = check_bit_const::<6>(self.io.lcd_control);

        &self.vram[TileAttribIndex {
            x,
            y,
            use_second_map,
        }]
    }
}

/// Translates the `index` (and attribute) gotten from the tile map into the data for that tile.
pub struct TileDataIndex {
    index: u8,
    attr: u8,
}

impl TileDataIndex {
    pub fn new(index: u8, attr: u8) -> Self {
        Self { index, attr }
    }
}

impl Index<TileDataIndex> for MemoryMap {
    type Output = [u8; 16];

    fn index(&self, TileDataIndex { index, attr }: TileDataIndex) -> &Self::Output {
        let index = if check_bit_const::<4>(self.io.lcd_control) {
            0 + (index as usize * 16)
        } else {
            match index {
                0..128 => 0x1000 + (index as usize * 16),
                128..=u8::MAX => 0x800 + ((index - 128) as usize * 16),
            }
        };

        let bank = if check_bit_const::<3>(attr) {
            &self.vram.vram[1]
        } else {
            &self.vram.vram[0]
        };

        (&bank[index..index + 16]).try_into().unwrap()
    }
}
