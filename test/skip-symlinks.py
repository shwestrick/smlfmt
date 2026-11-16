from pathlib import Path
import subprocess
import sys
import tempfile
import uuid


def check(name, source, skip, expected_success, cwd):
  project = cwd / 'project.mlb'
  project.write_text(str(source) + '\n')
  result = subprocess.run(
    [sys.argv[1], '--read-only', '-skip', str(skip), str(project)],
    cwd=cwd, capture_output=True, text=True, timeout=60)
  if result.returncode < 0 or 'unhandled exception' in (
      result.stdout + result.stderr).lower():
    raise AssertionError(name + ': crashed\n' + result.stdout + result.stderr)
  if (result.returncode == 0) != expected_success:
    raise AssertionError(name + '\n' + result.stdout + result.stderr)
  if expected_success and 'within a requested skipped path' not in result.stderr:
    raise AssertionError(name + ': expected a skipped path\n' + result.stderr)


with tempfile.TemporaryDirectory(prefix='smlfmt-symlinks-') as temp:
  root = Path(temp).resolve()
  real = root / 'real'
  real.mkdir()
  alias = root / 'alias'
  alias.symlink_to(real, target_is_directory=True)
  other = root / 'real-other'
  other.mkdir()
  (real / 'broken.sml').write_text('val val val\n')
  (other / 'broken.sml').write_text('val val val\n')

  cases = [
    ('alias source', alias / 'broken.sml', real, True),
    ('alias skip', real / 'broken.sml', alias, True),
    ('alias skip file', real / 'broken.sml', alias / 'broken.sml', True),
    ('alias source file', alias / 'broken.sml', real / 'broken.sml', True),
    ('missing source', alias / 'missing' / 'deep' / 'file.sml', real, True),
    ('missing skip directory', real / 'missing' / 'deep' / 'file.sml',
      alias / 'missing', True),
    ('missing skip file', real / 'missing' / 'deep' / 'file.sml',
      alias / 'missing' / 'deep' / 'file.sml', True),
    ('unrelated sibling', other / 'broken.sml', alias, False),
    ('unskipped missing file', other / 'missing.sml', alias, False),
  ]
  for case in cases:
    check(*case, cwd=root)

  # Preserve skipping by the written path when a child link points outside it.
  (real / 'linked').symlink_to(other, target_is_directory=True)
  check('lexical containment', real / 'linked' / 'broken.sml', real, True, root)

  # A relative skip path is resolved through symlinks too.
  check('relative alias skip', real / 'broken.sml', 'alias', True, root)
  check('relative alias skip file', real / 'broken.sml', 'alias/broken.sml',
    True, root)

  # A path whose first component doesn't exist in the root directory must not
  # be mistaken for a path of the same name in the working directory.
  name = 'smlfmt-test-' + uuid.uuid4().hex
  at_root = Path('/') / name
  assert not at_root.exists()
  in_cwd = root / name
  in_cwd.mkdir()
  (in_cwd / 'broken.sml').write_text('val val val\n')
  check('missing skip at root', in_cwd / 'broken.sml', at_root, False, root)
  check('missing source at root', at_root / 'broken.sml', in_cwd, False, root)
  check('missing source at root, relative skip', at_root / 'broken.sml', name,
    False, root)

  # getDir reports the physical cwd, even when entered through an alias.
  check('aliased cwd', alias / 'broken.sml', 'broken.sml', True, alias)

print('Symlink skip checks passed.')
