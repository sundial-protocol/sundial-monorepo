import {
  CML,
  generatePrivateKey,
  Lucid,
  PROTOCOL_PARAMETERS_DEFAULT,
  Provider,
  UTxO,
} from '@lucid-evolution/lucid';
import { describe, expect, it } from 'vitest';

import { buildPayment } from '../../src/services/payment.js';

// Uses the real Lucid on purpose: the output format is Lucid's choice, so a
// mock would hide the bug this guards against.
const minFeeA = 44;
const minFeeB = 155381;

const newWallet = () => {
  const privateKey = generatePrivateKey();
  const keyHash = CML.PrivateKey.from_bech32(privateKey).to_public().hash();
  const address = CML.EnterpriseAddress.new(0, CML.Credential.new_pub_key(keyHash))
    .to_address()
    .to_bech32();
  return { privateKey, address };
};

const signedPayment = async (inputs: number, lovelace: bigint) => {
  const sender = newWallet();
  const recipient = newWallet();
  const utxos: UTxO[] = Array.from({ length: inputs }, (_, i) => ({
    txHash: i.toString(16).padStart(64, '0'),
    outputIndex: 0,
    address: sender.address,
    assets: { lovelace: 10_000_000n },
  }));
  const provider = {
    getProtocolParameters: async () => ({ ...PROTOCOL_PARAMETERS_DEFAULT, minFeeA, minFeeB }),
    getUtxos: async () => utxos,
  } as unknown as Provider;

  const lucid = await Lucid(provider, 'Preprod');
  lucid.selectWallet.fromPrivateKey(sender.privateKey);
  const tx = await buildPayment(lucid, recipient.address, lovelace);
  const signed = await tx.sign.withPrivateKey(sender.privateKey).complete();
  return { tx: signed.toTransaction(), sender, recipient };
};

describe('buildPayment', () => {
  it('writes every output in the Conway format the node requires', async () => {
    const { tx, sender, recipient } = await signedPayment(1, 1_500_000n);
    const outputs = tx.body().outputs();

    expect(outputs.len()).toBe(2);
    for (let i = 0; i < outputs.len(); i++) {
      expect(outputs.get(i).kind()).toBe(CML.TransactionOutputKind.ConwayFormatTxOut);
    }
    expect(outputs.get(0).address().to_bech32()).toBe(recipient.address);
    expect(outputs.get(0).amount().coin()).toBe(1_500_000n);
    expect(outputs.get(1).address().to_bech32()).toBe(sender.address);
    expect(outputs.get(1).amount().coin()).toBe(10_000_000n - 1_500_000n - tx.body().fee());
  });

  it.each([
    [1, 1_500_000n],
    [40, 350_000_000n],
  ])('still pays the minimum fee with %i input(s)', async (inputs, lovelace) => {
    const { tx } = await signedPayment(inputs, lovelace);
    const minFee = BigInt(minFeeA * tx.to_cbor_bytes().length + minFeeB);

    expect(tx.body().fee()).toBeGreaterThanOrEqual(minFee);
  });

  it('is signed over the rebuilt body', async () => {
    const { tx } = await signedPayment(1, 1_500_000n);
    const witness = tx.witness_set().vkeywitnesses()!.get(0);
    const hash = CML.hash_transaction(tx.body()).to_raw_bytes();

    expect(witness.vkey().verify(hash, witness.ed25519_signature())).toBe(true);
  });
});
