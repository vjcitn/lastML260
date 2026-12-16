#!/usr/bin/env python3
"""Score protein sequences with ESM-2, run as a separate process from R.

Usage: python esm_score.py request.json response.json

request.json: {"model": <hf id>, "mode": "logprobs" | "scan" | "embed", "items": [...]}
  logprobs: items = [{"seq": ..., "pos": <1-based>}, ...]
            -> per item, 20 log-probabilities (order ACDEFGHIKLMNPQRSTVWY) at the
               masked position
  scan:     items = [{"seq": ...}, ...]
            -> per item, a list (one entry per residue) of 20 log-probabilities
  embed:    items = [{"seq": ...}, ...]
            -> per item, the mean-pooled final-layer embedding
"""
import json
import sys

import torch
from transformers import AutoTokenizer, EsmForMaskedLM

AAS = "ACDEFGHIKLMNPQRSTVWY"
WINDOW = 1022  # ESM-2 accepts at most 1022 residues


def window(seq, pos1):
    """Centre a window of at most WINDOW residues on 1-based position pos1."""
    n = len(seq)
    if n <= WINDOW:
        return seq, pos1 - 1
    start = max(0, min(pos1 - 1 - WINDOW // 2, n - WINDOW))
    return seq[start:start + WINDOW], pos1 - 1 - start


def main(req_path, out_path):
    with open(req_path) as f:
        req = json.load(f)
    tok = AutoTokenizer.from_pretrained(req["model"])
    mdl = EsmForMaskedLM.from_pretrained(req["model"]).eval()
    aa_ids = [tok.convert_tokens_to_ids(a) for a in AAS]

    def logprobs(seq, pos1):
        s, p0 = window(seq, pos1)
        enc = tok(s, return_tensors="pt")
        enc["input_ids"][0, p0 + 1] = tok.mask_token_id  # +1: leading <cls> token
        with torch.no_grad():
            logits = mdl(**enc).logits[0, p0 + 1]
        lp = torch.log_softmax(logits, dim=-1)
        return [float(lp[i]) for i in aa_ids]

    mode = req["mode"]
    if mode == "logprobs":
        out = [logprobs(it["seq"], int(it["pos"])) for it in req["items"]]
    elif mode == "scan":
        out = [[logprobs(it["seq"], j) for j in range(1, len(it["seq"]) + 1)]
               for it in req["items"]]
    elif mode == "embed":
        out = []
        for it in req["items"]:
            enc = tok(it["seq"][:WINDOW], return_tensors="pt")
            with torch.no_grad():
                h = mdl.esm(**enc).last_hidden_state[0]
            out.append(h[1:-1].mean(dim=0).tolist())  # drop <cls> and <eos>
    else:
        raise SystemExit("unknown mode: " + mode)

    with open(out_path, "w") as f:
        json.dump(out, f)


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
