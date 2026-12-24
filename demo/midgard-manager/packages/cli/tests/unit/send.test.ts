import { describe, expect, it } from 'vitest';

import { parseAdaToLovelace } from '../../src/commands/send.js';

describe('parseAdaToLovelace', () => {
  it('treats a bare integer as whole ADA (6 implied decimals)', () => {
    expect(parseAdaToLovelace('1')).toBe(1_000_000n);
    expect(parseAdaToLovelace('0')).toBe(0n);
    expect(parseAdaToLovelace('123')).toBe(123_000_000n);
  });

  it('scales the fractional part to 6 decimal places', () => {
    expect(parseAdaToLovelace('1.5')).toBe(1_500_000n);
    expect(parseAdaToLovelace('10.5')).toBe(10_500_000n);
    expect(parseAdaToLovelace('1.123456')).toBe(1_123_456n);
    expect(parseAdaToLovelace('0.000001')).toBe(1n);
    expect(parseAdaToLovelace('0.0')).toBe(0n);
  });

  it('accepts a trailing dot with no fractional digits', () => {
    expect(parseAdaToLovelace('2.')).toBe(2_000_000n);
  });

  it('rejects more than 6 fractional digits', () => {
    expect(() => parseAdaToLovelace('1.1234567')).toThrow(/Invalid amount/);
  });

  it('rejects a missing or non-numeric whole part', () => {
    expect(() => parseAdaToLovelace('')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('.5')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('abc')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('-1')).toThrow(/Invalid amount/);
  });

  it('rejects more than one decimal point', () => {
    expect(() => parseAdaToLovelace('1.5.9')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('1.5.invalid')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('1..5')).toThrow(/Invalid amount/);
  });

  it('rejects a non-numeric fractional part', () => {
    expect(() => parseAdaToLovelace('1.5e3')).toThrow(/Invalid amount/);
    expect(() => parseAdaToLovelace('1,5')).toThrow(/Invalid amount/);
  });
});
