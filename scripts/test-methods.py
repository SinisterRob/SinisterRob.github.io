"""Compile every published example as a standalone program and check its output."""
from pathlib import Path
from subprocess import PIPE, run
from tempfile import TemporaryDirectory
from methods import methods, libraries

with TemporaryDirectory() as tmp:
    for key, library in libraries.items():
        root = Path(tmp) / key
        (root / 'src/bin').mkdir(parents=True)
        (root / 'Cargo.toml').write_text(f'''[package]
name = "check-{key}"
version = "0.0.0"
edition = "2024"
publish = false
[dependencies]
{library.name} = "={library.version}"
''')
        for method in methods:
            if method.library != key:
                continue
            (root / 'src/bin' / (method.slug + '.rs')).write_text(method.code)
            cmd = ['cargo', 'run', '--quiet', '--target-dir', tmp + '/target', '--bin', method.slug]
            output = run(cmd, cwd=root, stdout=PIPE, text=True, check=True).stdout.strip()
            if output != method.result:
                raise ValueError(f'{method.slug}: expected {method.result}, got {output}')
            print(method.slug, output)
