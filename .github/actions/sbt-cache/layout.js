// Writes setup-java v6's sbt cache paths and key prefix (src/cache.ts) to $GITHUB_OUTPUT. actions/cache matches an entry
// only when the path list is the same string for string, so reproducing them exactly keeps the caches setup-java saved.
const fs = require('fs');
const os = require('os');
const { join } = require('path');

const home = os.homedir();
const coursier =
  os.type() === 'Linux' ? join(home, '.cache', 'coursier')
  : os.type() === 'Darwin' ? join(home, 'Library', 'Caches', 'Coursier')
  : join(home, 'AppData', 'Local', 'Coursier', 'Cache');
const paths = [
  join(home, '.ivy2', 'cache'),
  join(home, '.sbt'),
  coursier,
  '!' + join(home, '.sbt', '*.lock'),
  '!' + join(home, '**', 'ivydata-*.properties'),
];

fs.appendFileSync(
  process.env.GITHUB_OUTPUT,
  `prefix=setup-java-${process.env.RUNNER_OS}-${process.arch}-sbt-\npaths<<SBT_CACHE_PATHS\n${paths.join('\n')}\nSBT_CACHE_PATHS\n`,
);
