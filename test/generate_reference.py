#!/usr/bin/env python3
"""Generate reference tokenizations for BPE tests.

Run once manually:
    python3 test/generate_reference.py

Requires: pip install transformers
"""
import json
from transformers import AutoTokenizer

models = {
    "gpt2": "openai-community/gpt2",
    "smollm2": "HuggingFaceTB/SmolLM2-135M",
}

test_strings = [
    "Hello, world!",
    " Hello",
    "",
    "  \n  ",
    "café",
    "I'm can't",
    "let x = 42",
    "\U0001f389",
    "\u4f60\u597d",
    "The quick brown fox jumps over the lazy dog.",
    "  hello  ",
    "\t\n",
    "a",
]

for name, model_id in models.items():
    tok = AutoTokenizer.from_pretrained(model_id)
    references = {}
    print(f"(* {name}: {model_id}, vocab_size={tok.vocab_size} *)")
    for s in test_strings:
        ids = tok.encode(s, add_special_tokens=False)
        references[s] = ids
        print(f"  (* {repr(s)} -> {ids} *)")
    print()

    # Write JSON fixture
    with open(f"test/fixtures/{name}_reference.json", "w") as f:
        json.dump(references, f, ensure_ascii=False, indent=2)
    print(f"  Wrote test/fixtures/{name}_reference.json")
