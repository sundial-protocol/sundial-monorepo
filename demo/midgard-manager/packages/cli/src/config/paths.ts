import { dirname, join } from 'path';
import { fileURLToPath } from 'url';

// tsup bundles this package into a single dist/bin.js, so at runtime
// import.meta.url is always <package-root>/dist, wherever the source file
// sits: dist -> cli -> packages -> midgard-manager is 3 levels up. Keep the
// calculation here only, so that every command reads and writes the same files.
const DIST_DIR = dirname(fileURLToPath(import.meta.url));

/** demo/midgard-manager/config */
export const CONFIG_DIR = join(DIST_DIR, '../../..', 'config');
export const NODE_CONFIG_PATH = join(CONFIG_DIR, 'node.json');
export const SETTINGS_PATH = join(CONFIG_DIR, 'settings.json');
