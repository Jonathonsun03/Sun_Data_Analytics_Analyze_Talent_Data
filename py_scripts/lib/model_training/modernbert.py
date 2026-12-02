"""Fine-tune a local ModernBERT snapshot as a binary CP13 classifier."""

from py_scripts.lib.model_training.nlp_remote import require_nlp_worker
from py_scripts.lib.model_training.source import require_study_allowed

MAX_LENGTH = 512
LEARNING_RATE = 2e-5


def encode_batch(tokenizer, rows, device, context):
    # The target is the first sequence so truncation favors keeping it intact.
    return tokenizer(
        rows["target_text"].tolist(),
        rows["context_text"].tolist() if context == "prior4" else None,
        padding=True, truncation="longest_first", max_length=MAX_LENGTH,
        return_tensors="pt",
    ).to(device)


def train_epoch(model, tokenizer, optimizer, train, batch_size, device, torch, context):
    model.train()
    for start in range(0, len(train), batch_size):
        if start % (100 * batch_size) == 0:
            require_study_allowed()
        batch = train.iloc[start:start + batch_size]
        tokens = encode_batch(tokenizer, batch, device, context)
        labels = torch.tensor(batch["archived_label"].tolist(), device=device)
        optimizer.zero_grad(set_to_none=True)
        model(**tokens, labels=labels).loss.backward()
        optimizer.step()


def predict_probabilities(model, tokenizer, rows, batch_size, device, torch, context):
    model.eval()
    scores = []
    with torch.inference_mode():
        for start in range(0, len(rows), batch_size):
            if start % (100 * batch_size) == 0:
                require_study_allowed()
            tokens = encode_batch(tokenizer, rows.iloc[start:start + batch_size], device, context)
            scores.extend(model(**tokens).logits.softmax(dim=-1)[:, 1].cpu().tolist())
    return scores


def load_modernbert(checkpoint):
    require_nlp_worker()
    if not checkpoint.is_dir():
        raise ValueError("Supply a local ModernBERT checkpoint directory")
    try:
        import torch
        from transformers import AutoConfig, AutoModelForSequenceClassification, AutoTokenizer
    except ImportError as exc:
        raise RuntimeError("ModernBERT training requires PyTorch and Transformers") from exc

    if not torch.cuda.is_available():
        raise RuntimeError("ModernBERT training requires CUDA access inside CT 106")
    device = torch.device("cuda")
    config = AutoConfig.from_pretrained(
        checkpoint, num_labels=2, local_files_only=True,
    )
    if config.model_type != "modernbert":
        raise ValueError("The checkpoint must use the ModernBERT architecture")
    config.reference_compile = False
    tokenizer = AutoTokenizer.from_pretrained(checkpoint, local_files_only=True)
    model = AutoModelForSequenceClassification.from_pretrained(
        checkpoint, config=config, attn_implementation="eager", local_files_only=True,
    ).to(device)
    return model, tokenizer, device, torch


def fit_modernbert(train, validation, model_dir, *, checkpoint, seed, epochs, batch_size, context):
    require_nlp_worker()
    if epochs < 1 or batch_size < 1:
        raise ValueError("Epochs and batch size must be positive")

    from transformers import set_seed

    set_seed(seed)
    model, tokenizer, device, torch = load_modernbert(checkpoint)
    optimizer = torch.optim.AdamW(model.parameters(), lr=LEARNING_RATE)
    for epoch in range(epochs):
        shuffled = train.sample(frac=1, random_state=seed + epoch)
        train_epoch(model, tokenizer, optimizer, shuffled, batch_size, device, torch, context)

    def predict(rows):
        return predict_probabilities(model, tokenizer, rows, batch_size, device, torch, context)

    model.save_pretrained(model_dir)
    tokenizer.save_pretrained(model_dir)
    return predict(validation), predict
