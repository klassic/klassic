//! Publish the files of `klassic build`. The previous executable stays in
//! place until every file, including any application resources, is ready.

use std::fs;
use std::io::{self, Write};
#[cfg(unix)]
use std::os::unix::fs::PermissionsExt;
use std::path::{Path, PathBuf};

use klassic_native::NativeTarget;
use klassic_native::application::{linux_application, macos_application, windows_application};
use klassic_native::icon::Icon;

use crate::cli::ProgramKind;
use crate::{report, unique_name};

pub fn write(
    output: PathBuf,
    kind: ProgramKind,
    target: NativeTarget,
    bytes: Vec<u8>,
    mut inputs: Vec<PathBuf>,
) -> Result<(), u8> {
    let ProgramKind::Windowed { icon } = kind else {
        return stage(output, &bytes, true, &inputs)?.publish();
    };
    let icon = match icon {
        Some(path) => {
            let read = fs::read(&path).map_err(|error| error.to_string());
            let icon = read
                .and_then(|bytes| Icon::read(&bytes))
                .map_err(|error| report(format!("the icon {}: {error}", path.display())))?;
            inputs.push(path);
            Some(icon)
        }
        None => None,
    };
    let image = match target {
        NativeTarget::WindowsX86_64 => windows_application(bytes, icon.as_ref()),
        NativeTarget::LinuxX86_64 | NativeTarget::LinuxAarch64 => {
            linux_application(bytes, icon.as_ref())
        }
        NativeTarget::MacosAarch64 => {
            let mut bundle = output;
            if bundle.extension().is_none_or(|ending| ending != "app") {
                bundle.as_mut_os_string().push(".app");
            }
            let name = bundle.file_stem().unwrap_or_default().to_string_lossy();
            let files = macos_application(&name, bytes, icon.as_ref());
            let mut staged = Vec::new();
            for (at, (file, bytes)) in files.into_iter().enumerate() {
                let path = bundle.join(file);
                let directory = path.parent().unwrap_or(&bundle);
                fs::create_dir_all(directory)
                    .map_err(|error| report(format!("{}: {error}", directory.display())))?;
                staged.push(stage(path, &bytes, at == 0, &inputs)?);
            }
            // The executable comes first from macos_application. Replace
            // it last, by a fresh file so macOS sees the new signature.
            for file in staged.into_iter().rev() {
                file.publish()?;
            }
            return Ok(());
        }
    };
    stage(output, &image, true, &inputs)?.publish()
}

fn output_error(path: &Path, error: io::Error) -> u8 {
    eprintln!("{}: {error}", path.display());
    1
}

fn check_destination(output: &Path, inputs: &[PathBuf]) -> Result<(), u8> {
    let metadata = match fs::symlink_metadata(output) {
        Err(error) if error.kind() == io::ErrorKind::NotFound => return Ok(()),
        Err(error) => return Err(output_error(output, error)),
        Ok(metadata) => metadata,
    };
    if !metadata.is_file() {
        return Err(report(format!(
            "{}: build output must be a regular file",
            output.display()
        )));
    }
    let destination = identity(output).map_err(|error| output_error(output, error))?;
    for input in inputs {
        if identity(input).map_err(|error| output_error(input, error))? == destination {
            return Err(report(format!(
                "{}: refusing to overwrite build input {}",
                output.display(),
                input.display()
            )));
        }
    }
    if metadata.permissions().readonly() {
        return Err(output_error(output, io::ErrorKind::PermissionDenied.into()));
    }
    Ok(())
}

// Canonical paths alone miss two hard links to the same file.
#[cfg(unix)]
fn identity(path: &Path) -> io::Result<(u64, u64)> {
    use std::os::unix::fs::MetadataExt;
    let metadata = fs::metadata(path)?;
    Ok((metadata.dev(), metadata.ino()))
}

#[cfg(windows)]
fn identity(path: &Path) -> io::Result<[u64; 3]> {
    use std::os::windows::fs::OpenOptionsExt;
    use std::os::windows::io::{AsRawHandle, RawHandle};

    // Stable Rust does not expose file IDs on Windows. FileIdInfo returns
    // the volume serial number and a 128-bit identifier, also on ReFS.
    const FILE_ID_INFO: i32 = 18;
    #[link(name = "kernel32")]
    unsafe extern "system" {
        fn GetFileInformationByHandleEx(
            file: RawHandle,
            class: i32,
            buffer: *mut std::ffi::c_void,
            length: u32,
        ) -> i32;
    }
    let file = fs::File::options().access_mode(0).open(path)?;
    let mut id = [0_u64; 3];
    // SAFETY: the handle stays open for the call. The output buffer is
    // aligned for FILE_ID_INFO (one u64 and 16 bytes), and we pass its size.
    let success = unsafe {
        GetFileInformationByHandleEx(
            file.as_raw_handle(),
            FILE_ID_INFO,
            id.as_mut_ptr().cast(),
            size_of_val(&id) as u32,
        )
    };
    if success == 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(id)
}

#[cfg(not(any(unix, windows)))]
fn identity(path: &Path) -> io::Result<PathBuf> {
    fs::canonicalize(path)
}

struct Staged {
    temporary: Option<PathBuf>,
    destination: PathBuf,
}

impl Drop for Staged {
    fn drop(&mut self) {
        if let Some(path) = &self.temporary {
            let _ = fs::remove_file(path);
        }
    }
}

impl Staged {
    fn publish(mut self) -> Result<(), u8> {
        fs::rename(self.temporary.as_ref().unwrap(), &self.destination)
            .map_err(|error| output_error(&self.destination, error))?;
        self.temporary = None;
        Ok(())
    }
}

fn stage(
    destination: PathBuf,
    bytes: &[u8],
    executable: bool,
    inputs: &[PathBuf],
) -> Result<Staged, u8> {
    check_destination(&destination, inputs)?;
    let temporary = destination.with_file_name(unique_name(".klassic-build"));
    // Start cleanup only once we own the temporary file.
    let mut file =
        fs::File::create_new(&temporary).map_err(|error| output_error(&destination, error))?;
    let staged = Staged {
        temporary: Some(temporary),
        destination,
    };
    let error = |error| output_error(&staged.destination, error);
    file.write_all(bytes).map_err(error)?;
    if executable {
        #[cfg(unix)]
        file.set_permissions(fs::Permissions::from_mode(0o755))
            .map_err(error)?;
    }
    file.sync_all().map_err(error)?;
    Ok(staged)
}
