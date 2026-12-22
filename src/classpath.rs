//! Class file bytes on the boot class path: directories and jars. Jars are
//! memory-mapped, so only the pages of classes actually loaded are touched.
use crate::zipindex::{self, ZipIndex};
use std::path::{Path, PathBuf};

pub enum Entry {
    Dir(PathBuf),
    Jar(ZipIndex),
}

#[derive(Default)]
pub struct ClassPath {
    pub entries: Vec<Entry>,
}

impl ClassPath {
    pub fn add_path(&mut self, list: &str) -> std::io::Result<()> {
        for p in list.split(':').filter(|p| !p.is_empty()) {
            let l = p.to_ascii_lowercase();
            self.entries.push(if l.ends_with(".jar") || l.ends_with(".zip") {
                Entry::Jar(ZipIndex::open(Path::new(p), true)?)
            } else {
                Entry::Dir(p.into())
            });
        }
        Ok(())
    }

    /// The bytes of `class_name` ("java/lang/Object").
    pub fn read(&self, class_name: &[u8]) -> std::io::Result<Option<Vec<u8>>> {
        let mut file = class_name.to_vec();
        file.extend_from_slice(b".class");
        for e in &self.entries {
            match e {
                Entry::Jar(j) => {
                    if let Some(off) = j.find(&file) {
                        return read_entry(j, off).map(Some);
                    }
                }
                Entry::Dir(d) => {
                    let Ok(name) = std::str::from_utf8(&file) else { continue };
                    match std::fs::read(d.join(name)) {
                        Ok(b) => return Ok(Some(b)),
                        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {}
                        Err(e) => return Err(e),
                    }
                }
            }
        }
        Ok(None)
    }
}

fn read_entry(j: &ZipIndex, off: u32) -> std::io::Result<Vec<u8>> {
    let bad = || std::io::Error::new(std::io::ErrorKind::InvalidData, "bad zip entry");
    let e = j.entry(off);
    let loc = j.data.get(e.loc_offset as usize..).filter(|d| d.len() >= zipindex::LOCAL_HEADER_LEN).ok_or_else(bad)?;
    let start = zipindex::data_offset(loc, e.loc_offset).ok_or_else(bad)? as usize;
    let stored = if e.method == 0 { e.size } else { e.csize } as usize;
    let input = j.data.get(start..start + stored).ok_or_else(bad)?;
    if e.method == 0 {
        return Ok(input.to_vec());
    }
    let mut out = Vec::with_capacity(e.size as usize);
    let mut z = flate2::Decompress::new(false);
    z.decompress_vec(input, &mut out, flate2::FlushDecompress::Finish).map_err(|_| bad())?;
    if out.len() as u64 != e.size { Err(bad()) } else { Ok(out) }
}
