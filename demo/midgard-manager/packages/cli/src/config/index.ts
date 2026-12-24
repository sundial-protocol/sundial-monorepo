import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';

import { Effect } from 'effect';
import * as S from 'effect/Schema';

import { MidgardError } from '../utils/errors.js';
import { CONFIG_DIR, SETTINGS_PATH } from './paths.js';
import { configSchema, defaultConfig, type MidgardConfig } from './schema.js';

// Ensure config directory exists
const ensureConfigDir = Effect.try({
  try: () => {
    if (!existsSync(CONFIG_DIR)) {
      mkdirSync(CONFIG_DIR, { recursive: true });
    }
  },
  catch: (error) => {
    throw MidgardError.config(`Failed to create config directory: ${error}`);
  },
});

// Load configuration
export const loadConfig = Effect.gen(function* (_) {
  yield* _(ensureConfigDir);

  return yield* _(
    Effect.try({
      try: () => {
        if (!existsSync(SETTINGS_PATH)) {
          writeFileSync(SETTINGS_PATH, JSON.stringify(defaultConfig, null, 2));
          return defaultConfig;
        }

        const configFile = readFileSync(SETTINGS_PATH, 'utf-8');
        const parsedConfig = JSON.parse(configFile);
        return S.decodeSync(configSchema)(parsedConfig);
      },
      catch: (error) => {
        throw MidgardError.config(`Failed to load config: ${error}`);
      },
    })
  );
});

// Save configuration
export const saveConfig = (config: MidgardConfig) =>
  Effect.gen(function* (_) {
    yield* _(ensureConfigDir);

    return yield* _(
      Effect.try({
        try: () => {
          writeFileSync(SETTINGS_PATH, JSON.stringify(config, null, 2));
          return config;
        },
        catch: (error) => {
          throw MidgardError.config(`Failed to save config: ${error}`);
        },
      })
    );
  });
