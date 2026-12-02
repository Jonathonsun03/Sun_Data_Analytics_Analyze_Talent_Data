"""Serve the pinned FullStop model on CT 106's dedicated GTX 1060."""

import sys
from pathlib import Path


def main() -> None:
    sys.path.insert(0, str(Path(__file__).resolve().parent / "python" / "lib"))

    import torch
    import uvicorn
    from fastapi import FastAPI
    from nlp_inference.api import app as inference_app
    from nlp_inference.model_manager import PUNCTUATION_MODEL_ID
    from nlp_inference.schemas import PunctuationRequest, PunctuationResponse

    if torch.cuda.device_count() != 1 or "GTX 1060" not in torch.cuda.get_device_name(0):
        raise RuntimeError("The FullStop worker requires exactly one visible device, the GTX 1060")

    manager = inference_app.state.model_manager
    app = FastAPI()

    @app.get("/health")
    def health() -> dict[str, str]:
        return {"status": "ok", "device": torch.cuda.get_device_name(0)}

    @app.post("/v1/punctuate", response_model=PunctuationResponse)
    def punctuate(request: PunctuationRequest) -> PunctuationResponse:
        return PunctuationResponse(
            model=PUNCTUATION_MODEL_ID,
            text=manager.restore_punctuation(request.text),
        )

    uvicorn.run(app, host="127.0.0.1", port=18001)


if __name__ == "__main__":
    main()
