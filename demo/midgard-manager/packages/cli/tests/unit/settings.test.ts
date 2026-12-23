import * as S from 'effect/Schema';
import { readFileSync } from 'fs';
import { expect, it } from 'vitest';

import { configSchema } from '../../src/config/schema.js';

// Interactive mode refuses to start if this file doesn't match the schema.
it('ships a settings.json that matches the config schema', () => {
  const file = new URL('../../../../config/settings.json', import.meta.url);
  const settings = JSON.parse(readFileSync(file, 'utf-8'));

  expect(S.decodeUnknownSync(configSchema)(settings)).toEqual(settings);
});
