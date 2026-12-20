import { CML, LucidEvolution, TxSignBuilder } from '@lucid-evolution/lucid';

/**
 * Build an unsigned plain payment that sundial-node will accept.
 *
 * Lucid writes outputs without a datum in the legacy (Alonzo) format, and the
 * node only decodes Conway-format ones (demo/midgard-ts/src/cardano.ts). It
 * rejects the rest after POST /submit has already returned 200. So rebuild the
 * outputs here, before signing, since this changes the transaction hash.
 */
export const buildPayment = async (
  lucid: LucidEvolution,
  to: string,
  lovelace: bigint
): Promise<TxSignBuilder> => {
  const tx = (await lucid.newTx().pay.ToAddress(to, { lovelace }).complete()).toTransaction();
  const body = tx.body();

  const outputs = CML.TransactionOutputList.new();
  for (let i = 0; i < body.outputs().len(); i++) {
    const output = body.outputs().get(i);
    outputs.add(
      CML.TransactionOutput.new_conway_format_tx_out(
        CML.ConwayFormatTxOut.new(output.address(), output.amount())
      )
    );
  }

  // A plain payment's body holds nothing besides inputs, outputs and fee.
  const rebuilt = CML.Transaction.new(
    CML.TransactionBody.new(body.inputs(), outputs, body.fee()),
    tx.witness_set(),
    true
  );
  return lucid.fromTx(rebuilt.to_cbor_hex());
};
