//! The icon of an application: read from a PNG, scaled to the sizes that a
//! system wants, and written as a PNG or as the bitmap of a Windows icon.

/// A square picture, four bytes for each dot: red, green, blue and opacity.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Icon {
    size: usize,
    dots: Vec<u8>,
}

const PNG_START: &[u8] = b"\x89PNG\r\n\x1a\n";
const ICO_START: &[u8] = &[0, 0, 1, 0];

fn short(bytes: &[u8], at: usize) -> Option<u16> {
    let two = bytes.get(at..at + 2)?;
    Some(u16::from_le_bytes(two.try_into().ok()?))
}

fn long(bytes: &[u8], at: usize) -> Option<u32> {
    let four = bytes.get(at..at + 4)?;
    Some(u32::from_le_bytes(four.try_into().ok()?))
}

impl Icon {
    /// The picture in a PNG file, or the largest one in an ICO file. It must be
    /// square, and at least 16 dots wide.
    pub fn read(file: &[u8]) -> Result<Self, String> {
        if file.starts_with(ICO_START) {
            Self::read_ico(file)
        } else {
            Self::read_png(file)
        }
    }

    fn read_ico(file: &[u8]) -> Result<Self, String> {
        let cut = || "the file is cut off or damaged".to_string();
        let count = usize::from(short(file, 4).ok_or_else(cut)?);
        let entries = file.get(6..6 + 16 * count).ok_or_else(cut)?;
        // A width of 0 stands for 256. Of two in one size, more colors are better.
        let largest = entries
            .chunks(16)
            .max_by_key(|entry| (entry[0].wrapping_sub(1), short(entry, 6)))
            .ok_or("there is no picture in it")?;
        let size = long(largest, 8).ok_or_else(cut)? as usize;
        let start = long(largest, 12).ok_or_else(cut)? as usize;
        let picture = start
            .checked_add(size)
            .and_then(|end| file.get(start..end))
            .ok_or_else(cut)?;
        if picture.starts_with(PNG_START) {
            Self::read_png(picture)
        } else {
            Self::read_bitmap(picture).ok_or_else(cut)?
        }
    }

    /// A bitmap as icons hold it: from the bottom up, blue before red, and below
    /// it a mask with a bit for each dot that is clear.
    fn read_bitmap(bytes: &[u8]) -> Option<Result<Self, String>> {
        let start = long(bytes, 0)? as usize;
        let (size, both) = (long(bytes, 4)? as usize, long(bytes, 8)? as usize);
        let depth = usize::from(short(bytes, 14)?);
        if both != size * 2 || !(16..=256).contains(&size) {
            return Some(Err(format!(
                "it is {size} by {} dots; an icon is square, best 1024 by 1024",
                both / 2
            )));
        }
        if !matches!(depth, 1 | 4 | 8 | 24 | 32) || long(bytes, 16)? != 0 {
            return Some(Err("its picture is of a kind that is not known".into()));
        }
        let colors = match (depth, long(bytes, 32)? as usize) {
            (24 | 32, _) => 0,
            (_, 0) => 1 << depth,
            (_, some) => some,
        };
        let palette = bytes.get(start..start.checked_add(colors.checked_mul(4)?)?)?;
        let rows = bytes.get(start + palette.len()..)?;
        // Each line fills whole groups of 4 bytes.
        let line = (size * depth).div_ceil(32) * 4;
        let mask_line = size.div_ceil(32) * 4;
        let mask = rows.get(line * size..);
        let mut dots = Vec::with_capacity(size * size * 4);
        for y in (0..size).rev() {
            let row = rows.get(y * line..(y + 1) * line)?;
            for x in 0..size {
                let color = if depth >= 24 {
                    row.get(x * depth / 8..)?
                } else {
                    let place = x * depth;
                    let number = row[place / 8] >> (8 - depth - place % 8);
                    let number = usize::from(number) & ((1 << depth) - 1);
                    palette.get(number * 4..)?
                };
                let is_clear = mask
                    .and_then(|mask| mask.get(y * mask_line + x / 8))
                    .is_some_and(|bits| bits & (0x80 >> (x % 8)) != 0);
                let opacity = match depth {
                    32 => *color.get(3)?,
                    _ if is_clear => 0,
                    _ => 255,
                };
                dots.extend([*color.get(2)?, *color.get(1)?, color[0], opacity]);
            }
        }
        Some(Ok(Self { size, dots }))
    }

    fn read_png(png: &[u8]) -> Result<Self, String> {
        let bytes = png
            .strip_prefix(PNG_START)
            .ok_or("it is neither a PNG nor an ICO file")?;
        let cut = || "the file is cut off or damaged".to_string();
        let mut at = 0;
        let mut header = None;
        let mut palette: &[u8] = &[];
        let mut opacity: &[u8] = &[];
        let mut packed = Vec::new();
        loop {
            let length = bytes.get(at..at + 4).ok_or_else(cut)?;
            let length = u32::from_be_bytes(length.try_into().expect("4 bytes")) as usize;
            let kind = bytes.get(at + 4..at + 8).ok_or_else(cut)?;
            let end = (at + 8).checked_add(length).ok_or_else(cut)?;
            let content = bytes.get(at + 8..end).ok_or_else(cut)?;
            match kind {
                b"IHDR" => header = Some(<[u8; 13]>::try_from(content).map_err(|_| cut())?),
                b"PLTE" => palette = content,
                b"tRNS" => opacity = content,
                b"IDAT" => packed.extend_from_slice(content),
                b"IEND" => break,
                _ => {}
            }
            at = end + 4;
        }
        let header = header.ok_or_else(cut)?;
        let number =
            |at: usize| u32::from_be_bytes(header[at..at + 4].try_into().expect("4 bytes"));
        let (size, height) = (number(0) as usize, number(4) as usize);
        if size != height || !(16..=4096).contains(&size) {
            return Err(format!(
                "it is {size} by {height} dots; an icon is square, best 1024 by 1024"
            ));
        }
        let (depth, color, interlaced) = (header[8], header[9], header[12]);
        let channels = match color {
            0 | 3 => 1,
            2 => 3,
            4 => 2,
            6 => 4,
            _ => return Err(cut()),
        };
        if depth != 8 || interlaced != 0 {
            return Err(
                "it has to be written with 8 bits for each color and not interlaced".into(),
            );
        }
        let line = size * channels;
        let mut raw = inflate(packed.get(2..).ok_or_else(cut)?, size * (line + 1))
            .filter(|raw| raw.len() == size * (line + 1))
            .ok_or_else(cut)?;
        // Each line begins with how it was predicted.
        for row in 0..size {
            let start = row * (line + 1);
            let filter = raw[start];
            for i in 0..line {
                let here = start + 1 + i;
                let left = if i < channels {
                    0
                } else {
                    raw[here - channels]
                };
                let above = if row == 0 { 0 } else { raw[here - line - 1] };
                let corner = if row == 0 || i < channels {
                    0
                } else {
                    raw[here - line - 1 - channels]
                };
                let guess = match filter {
                    0 => 0,
                    1 => left,
                    2 => above,
                    3 => ((u16::from(left) + u16::from(above)) / 2) as u8,
                    4 => closest(left, above, corner),
                    _ => return Err(cut()),
                };
                raw[here] = raw[here].wrapping_add(guess);
            }
        }
        let mut dots = Vec::with_capacity(size * size * 4);
        for row in raw.chunks_exact(line + 1) {
            for dot in row[1..].chunks_exact(channels) {
                dots.extend_from_slice(&match color {
                    0 => [dot[0], dot[0], dot[0], 255],
                    2 => [dot[0], dot[1], dot[2], 255],
                    3 => {
                        let entry = usize::from(dot[0]);
                        let of = palette.get(entry * 3..entry * 3 + 3).ok_or_else(cut)?;
                        let see = opacity.get(entry).copied().unwrap_or(255);
                        [of[0], of[1], of[2], see]
                    }
                    4 => [dot[0], dot[0], dot[0], dot[1]],
                    _ => [dot[0], dot[1], dot[2], dot[3]],
                });
            }
        }
        Ok(Self { size, dots })
    }

    pub fn size(&self) -> usize {
        self.size
    }

    /// The same picture `size` dots wide: each dot is the mean of what it
    /// covers, weighted by opacity.
    pub fn scaled(&self, size: usize) -> Self {
        if size == self.size {
            return self.clone();
        }
        let by = self.size as f64 / size as f64;
        // For each new dot, the old ones it covers and how much of them.
        let spans: Vec<Vec<(usize, f64)>> = (0..size)
            .map(|at| {
                let from = at as f64 * by;
                let to = from + by;
                (from as usize..(to.ceil() as usize).min(self.size))
                    .map(|old| (old, to.min(old as f64 + 1.0) - from.max(old as f64)))
                    .filter(|(_, share)| *share > 0.0)
                    .collect()
            })
            .collect();
        let mut dots = Vec::with_capacity(size * size * 4);
        for rows in &spans {
            for columns in &spans {
                let mut sum = [0.0; 4];
                for (row, tall) in rows {
                    for (column, wide) in columns {
                        let old = &self.dots[(row * self.size + column) * 4..][..4];
                        let see = f64::from(old[3]) * tall * wide;
                        for (total, part) in sum.iter_mut().zip(&old[..3]) {
                            *total += f64::from(*part) * see;
                        }
                        sum[3] += see;
                    }
                }
                let see = sum[3];
                for total in &sum[..3] {
                    dots.push(if see > 0.0 {
                        (total / see).round() as u8
                    } else {
                        0
                    });
                }
                dots.push((see / (by * by)).round() as u8);
            }
        }
        Self { size, dots }
    }

    pub fn png(&self) -> Vec<u8> {
        let mut raw = Vec::with_capacity(self.size * (self.size * 4 + 1));
        for row in self.dots.chunks_exact(self.size * 4) {
            raw.push(0);
            raw.extend_from_slice(row);
        }
        let mut packed = vec![0x78, 0x01];
        packed.extend(deflate(&raw, self.size * 4 + 1));
        packed.extend(adler(&raw).to_be_bytes());
        let mut header = Vec::new();
        header.extend((self.size as u32).to_be_bytes());
        header.extend((self.size as u32).to_be_bytes());
        header.extend([8, 6, 0, 0, 0]);
        let mut out = PNG_START.to_vec();
        for (kind, content) in [(b"IHDR", header), (b"IDAT", packed), (b"IEND", Vec::new())] {
            out.extend((content.len() as u32).to_be_bytes());
            let from = out.len();
            out.extend(kind);
            out.extend(content);
            let sum = crc(&out[from..]);
            out.extend(sum.to_be_bytes());
        }
        out
    }

    /// The form Windows has had since its beginnings: a `BITMAPINFOHEADER`, the
    /// lines from the lowest up, and a mask that opacity makes needless.
    pub(crate) fn bitmap(&self) -> Vec<u8> {
        let size = self.size as u32;
        let mut out = Vec::new();
        for field in [40, size, 2 * size, 1 | 32 << 16, 0, 0, 0, 0, 0, 0] {
            out.extend(field.to_le_bytes());
        }
        for row in self.dots.chunks_exact(self.size * 4).rev() {
            for dot in row.as_chunks::<4>().0 {
                out.extend([dot[2], dot[1], dot[0], dot[3]]);
            }
        }
        let mask = self.size.div_ceil(32) * 4 * self.size;
        out.resize(out.len() + mask, 0);
        out
    }
}

/// The predictor of Paeth.
fn closest(left: u8, above: u8, corner: u8) -> u8 {
    let [a, b, c] = [left, above, corner].map(i32::from);
    let guess = a + b - c;
    let [to_a, to_b, to_c] = [a, b, c].map(|from| (guess - from).abs());
    if to_a <= to_b && to_a <= to_c {
        left
    } else if to_b <= to_c {
        above
    } else {
        corner
    }
}

fn adler(bytes: &[u8]) -> u32 {
    let (mut a, mut b) = (1u32, 0u32);
    for byte in bytes {
        a = (a + u32::from(*byte)) % 65521;
        b = (b + a) % 65521;
    }
    b << 16 | a
}

fn crc(bytes: &[u8]) -> u32 {
    let mut sum = !0u32;
    for byte in bytes {
        sum ^= u32::from(*byte);
        for _ in 0..8 {
            sum = sum >> 1 ^ if sum & 1 == 1 { 0xedb8_8320 } else { 0 };
        }
    }
    !sum
}

/// The base and the further bits of each code for a length, from 257 on, and
/// for a distance (RFC 1951, 3.2.5).
const LENGTHS: [(u16, u8); 29] = [
    (3, 0),
    (4, 0),
    (5, 0),
    (6, 0),
    (7, 0),
    (8, 0),
    (9, 0),
    (10, 0),
    (11, 1),
    (13, 1),
    (15, 1),
    (17, 1),
    (19, 2),
    (23, 2),
    (27, 2),
    (31, 2),
    (35, 3),
    (43, 3),
    (51, 3),
    (59, 3),
    (67, 4),
    (83, 4),
    (99, 4),
    (115, 4),
    (131, 5),
    (163, 5),
    (195, 5),
    (227, 5),
    (258, 0),
];

fn distance_code(code: usize) -> (usize, u8) {
    if code < 4 {
        (code + 1, 0)
    } else {
        let more = (code / 2 - 1) as u8;
        (((2 + code % 2) << more) + 1, more)
    }
}

struct Bits<'a> {
    bytes: &'a [u8],
    at: usize,
}

impl Bits<'_> {
    fn take(&mut self, count: u8) -> Option<usize> {
        let mut value = 0;
        for place in 0..count {
            let byte = *self.bytes.get(self.at / 8)?;
            value |= usize::from(byte >> (self.at % 8) & 1) << place;
            self.at += 1;
        }
        Some(value)
    }
}

/// How many codes there are of each length, and what they stand for in order.
struct Codes {
    counts: [usize; 16],
    symbols: Vec<usize>,
}

impl Codes {
    fn new(lengths: &[u8]) -> Self {
        let mut counts = [0; 16];
        for length in lengths {
            counts[usize::from(*length)] += 1;
        }
        counts[0] = 0;
        let mut symbols: Vec<usize> = (0..lengths.len()).filter(|at| lengths[*at] > 0).collect();
        symbols.sort_by_key(|at| lengths[*at]);
        Self { counts, symbols }
    }

    fn read(&self, bits: &mut Bits) -> Option<usize> {
        let (mut code, mut first, mut index) = (0, 0, 0);
        for count in &self.counts[1..] {
            code |= bits.take(1)?;
            if code < first + count {
                return self.symbols.get(index + code - first).copied();
            }
            index += count;
            first = (first + count) << 1;
            code <<= 1;
        }
        None
    }
}

/// What `packed` was before it was compressed, at most `limit` bytes of it.
fn inflate(packed: &[u8], limit: usize) -> Option<Vec<u8>> {
    let mut bits = Bits {
        bytes: packed,
        at: 0,
    };
    let mut out: Vec<u8> = Vec::new();
    loop {
        let last = bits.take(1)? == 1;
        let kind = bits.take(2)?;
        if kind == 0 {
            bits.at = bits.at.next_multiple_of(8);
            let length = bits.take(16)?;
            bits.take(16)?;
            let from = bits.at / 8;
            out.extend_from_slice(packed.get(from..from + length)?);
            bits.at += 8 * length;
        } else {
            let (letters, distances) = if kind == 1 {
                let mut lengths = [8u8; 288];
                lengths[144..256].fill(9);
                lengths[256..280].fill(7);
                (Codes::new(&lengths), Codes::new(&[5; 30]))
            } else if kind == 2 {
                const ORDER: [usize; 19] = [
                    16, 17, 18, 0, 8, 7, 9, 6, 10, 5, 11, 4, 12, 3, 13, 2, 14, 1, 15,
                ];
                let letters = bits.take(5)? + 257;
                let distances = bits.take(5)? + 1;
                let mut lengths = [0u8; 19];
                for place in &ORDER[..bits.take(4)? + 4] {
                    lengths[*place] = bits.take(3)? as u8;
                }
                let codes = Codes::new(&lengths);
                let mut lengths = Vec::new();
                while lengths.len() < letters + distances {
                    let (value, times) = match codes.read(&mut bits)? {
                        16 => (*lengths.last()?, bits.take(2)? + 3),
                        17 => (0, bits.take(3)? + 3),
                        18 => (0, bits.take(7)? + 11),
                        length => (length as u8, 1),
                    };
                    lengths.resize(lengths.len() + times, value);
                }
                (
                    Codes::new(&lengths[..letters]),
                    Codes::new(&lengths[letters..]),
                )
            } else {
                return None;
            };
            loop {
                let symbol = letters.read(&mut bits)?;
                if symbol < 256 {
                    out.push(symbol as u8);
                } else if symbol == 256 {
                    break;
                } else {
                    let (base, more) = *LENGTHS.get(symbol - 257)?;
                    let length = usize::from(base) + bits.take(more)?;
                    let (base, more) = distance_code(distances.read(&mut bits)?);
                    let from = out.len().checked_sub(base + bits.take(more)?)?;
                    for at in from..from + length {
                        out.push(out[at]);
                    }
                }
                if out.len() > limit {
                    return None;
                }
            }
        }
        if last {
            return Some(out);
        }
    }
}

/// Compress `raw`, whose lines are `line` bytes long, with the fixed codes: a
/// stretch that was the same 4 bytes earlier or a line above is a reference.
/// That is most of an icon.
fn deflate(raw: &[u8], line: usize) -> Vec<u8> {
    let mut out: Vec<u8> = Vec::new();
    let mut used = 0;
    // Codes come with their highest bit first, the numbers behind them do not.
    let mut put = |value: usize, count: u8, is_code: bool| {
        for place in 0..count {
            let shift = if is_code { count - 1 - place } else { place };
            if used % 8 == 0 {
                out.push(0);
            }
            *out.last_mut().expect("just pushed") |= ((value >> shift & 1) as u8) << (used % 8);
            used += 1;
        }
    };
    let letter = |put: &mut dyn FnMut(usize, u8, bool), symbol: usize| match symbol {
        0..144 => put(symbol + 0x30, 8, true),
        144..256 => put(symbol - 144 + 0x190, 9, true),
        256..280 => put(symbol - 256, 7, true),
        _ => put(symbol - 280 + 0xc0, 8, true),
    };
    put(1, 1, false);
    put(1, 2, false);
    let mut at = 0;
    while at < raw.len() {
        let same = |back: usize| {
            if back > at {
                return 0;
            }
            let most = (raw.len() - at).min(258);
            (0..most)
                .take_while(|i| raw[at + i] == raw[at + i - back])
                .count()
        };
        let (length, back) = [4, line]
            .into_iter()
            .filter(|back| *back <= 32768)
            .map(|back| (same(back), back))
            .max()
            .expect("two of them");
        if length < 4 {
            letter(&mut put, usize::from(raw[at]));
            at += 1;
            continue;
        }
        let code = LENGTHS
            .iter()
            .rposition(|(base, _)| usize::from(*base) <= length)
            .expect("lengths start at 3");
        let (base, more) = LENGTHS[code];
        letter(&mut put, 257 + code);
        put(length - usize::from(base), more, false);
        let code = (0..30)
            .rev()
            .find(|code| distance_code(*code).0 <= back)
            .expect("distances start at 1");
        let (base, more) = distance_code(code);
        put(code, 5, true);
        put(back - base, more, false);
        at += length;
    }
    letter(&mut put, 256);
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn disc(size: usize) -> Icon {
        let middle = size as f64 / 2.0;
        let mut dots = Vec::new();
        for y in 0..size {
            for x in 0..size {
                let far = (x as f64 + 0.5 - middle).hypot(y as f64 + 0.5 - middle);
                let see = if far < middle { 255 } else { 0 };
                dots.extend([(x * 255 / size) as u8, 90, (y * 255 / size) as u8, see]);
            }
        }
        Icon { size, dots }
    }

    #[test]
    fn a_png_is_read_as_it_was_written() {
        for size in [16, 100, 256] {
            let icon = disc(size);
            assert_eq!(Icon::read(&icon.png()), Ok(icon));
        }
    }

    /// An ICO file of pictures with their widths and depths.
    fn ico(pictures: &[(u8, u16, Vec<u8>)]) -> Vec<u8> {
        let mut file = vec![0, 0, 1, 0, pictures.len() as u8, 0];
        let mut at = 6 + 16 * pictures.len();
        for (width, depth, picture) in pictures {
            file.extend([*width, *width, 0, 0, 1, 0]);
            file.extend(depth.to_le_bytes());
            file.extend((picture.len() as u32).to_le_bytes());
            file.extend((at as u32).to_le_bytes());
            at += picture.len();
        }
        for (_, _, picture) in pictures {
            file.extend(picture);
        }
        file
    }

    #[test]
    fn the_largest_picture_of_an_ico_is_read() {
        let (small, large) = (disc(32), disc(256));
        let both = ico(&[(32, 32, small.bitmap()), (0, 32, large.png())]);
        assert_eq!(Icon::read(&both), Ok(large));
        let one = ico(&[(16, 32, disc(16).bitmap()), (32, 32, small.bitmap())]);
        assert_eq!(Icon::read(&one), Ok(small));
        for end in 0..one.len() - 200 {
            assert!(Icon::read(&one[..end]).is_err(), "{end}");
        }
        assert!(Icon::read(&ico(&[])).is_err());
    }

    /// As old icons are: two colors by number, and a mask.
    #[test]
    fn an_ico_with_a_palette_is_read() {
        let mut picture = Vec::new();
        for number in [40u32, 16, 32, 1 | (4 << 16), 0, 0, 0, 0, 2, 0] {
            picture.extend(number.to_le_bytes());
        }
        picture.extend([1, 2, 3, 0, 7, 8, 9, 0]);
        // Each line: the first dot has the second color, the last one is clear.
        for _ in 0..16 {
            picture.extend([0x10, 0, 0, 0, 0, 0, 0, 0]);
        }
        for _ in 0..16 {
            picture.extend([0, 1, 0, 0]);
        }
        let icon = Icon::read(&ico(&[(16, 4, picture)])).expect("it should be read");
        assert_eq!(icon.dots[..8], [9, 8, 7, 255, 3, 2, 1, 255]);
        assert_eq!(icon.dots[60..64], [3, 2, 1, 0]);
    }

    #[test]
    fn a_smaller_icon_keeps_its_colors() {
        let small = disc(256).scaled(32);
        assert_eq!(small.size(), 32);
        // The middle is covered, the corners are not.
        let dot = |x: usize, y: usize| &small.dots[(y * 32 + x) * 4..][..4];
        assert_eq!(dot(16, 16)[1], 90);
        assert_eq!(dot(16, 16)[3], 255);
        assert_eq!(dot(0, 0), [0, 0, 0, 0]);
        // An edge is partly covered.
        assert!((0..32).any(|x| !matches!(dot(x, 2)[3], 0 | 255)));
    }

    /// By `python3 -c 'import zlib; ...'`, with codes of its own.
    #[test]
    fn dynamic_codes_are_read() {
        let packed = [
            0x1d, 0xc6, 0x49, 0x01, 0x00, 0x00, 0x10, 0x40, 0xc0, 0xac, 0xa3, 0x7f, 0x88, 0x3d,
            0x3c, 0x20, 0x2a, 0x97, 0x9d, 0x37, 0x5e, 0x1d, 0x0c,
        ];
        let text = inflate(&packed, 1000).map(|text| String::from_utf8(text).unwrap());
        assert_eq!(text.as_deref(), Some("abaabbbabaababbaababaaaabaaabbbbbaa"));
    }

    #[test]
    fn what_is_no_icon_is_refused() {
        assert!(Icon::read(b"GIF89a").is_err());
        let png = disc(32).png();
        assert!(Icon::read(&png[..png.len() / 2]).is_err());
        let mut wide = png.clone();
        wide[19] = 16;
        let error = Icon::read(&wide).unwrap_err();
        assert!(error.starts_with("it is 16 by 32 dots"), "{error}");
    }
}
