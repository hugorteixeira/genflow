"""Private Modal deployment used by the Genflow video adapter. No public endpoints."""
import os
import modal

app = modal.App("genflow-wan-720p-v1")
weights = modal.Volume.from_name("genflow-wan-i2v-720p-v1")
results = modal.Volume.from_name("genflow-wan-results-v1", create_if_missing=True, version=2)


def install_attention():
    from huggingface_hub import snapshot_download
    folder = "build/torch28-cxx11-cu128-x86_64-linux"
    checkout = snapshot_download("kernels-community/sage_attention",
                                 revision="046dd7400e580918b95393a741d74caaf2cf6d26",
                                 allow_patterns=[folder + "/*"], local_dir="/opt/kernels")
    os.symlink(os.path.join(checkout, folder), "/opt/genflow_sage")


image = (modal.Image.debian_slim(python_version="3.11")
         .pip_install("torch==2.8.0", "torchvision==0.23.0", "diffusers==0.36.0",
                      "transformers==4.57.3", "accelerate==1.11.0", "huggingface-hub==0.36.0",
                      "sentencepiece==0.2.1", "ftfy==6.3.1", "imageio-ffmpeg==0.6.0",
                      "numpy==2.2.6", "pillow==11.3.0", "safetensors==0.6.2")
         .run_function(install_attention)
         .env({"HF_HUB_OFFLINE": "1", "TOKENIZERS_PARALLELISM": "false"}))


@app.cls(image=image, volumes={"/cache": weights.read_only(), "/output": results}, gpu="H200", cpu=4, memory=32768,
         min_containers=0, max_containers=int(os.getenv("GENFLOW_MODAL_MAX_CONTAINERS", "1")),
         scaledown_window=25, timeout=480, startup_timeout=600, retries=0,
         block_network=True)
class Wan:
    @modal.enter()
    def load(self):
        from time import monotonic
        start = monotonic()
        from pathlib import Path
        import json
        if not Path("/cache/ready.json").is_file():
            raise RuntimeError("Run genflow_modal_prepare.py before inference")
        cache = json.loads(Path("/cache/ready.json").read_text())
        import torch
        from accelerate import init_empty_weights
        from diffusers import (WanImageToVideoPipeline, WanTransformer3DModel,
                               AutoencoderKLWan, FlowMatchEulerDiscreteScheduler)
        from diffusers.loaders.single_file_utils import convert_wan_transformer_to_diffusers
        from safetensors import safe_open
        from transformers import UMT5EncoderModel, AutoTokenizer

        def expert(level):
            path, = [k for k in cache["wan"]["files"] if "_" + level + "_noise_" in k]
            with init_empty_weights():
                tr = WanTransformer3DModel.from_config(
                    WanTransformer3DModel.load_config("/cache/base/transformer"))
            with safe_open("/cache/wan/" + path, framework="pt", device="cpu") as tensors:
                state = {k: tensors.get_tensor(k).to("cuda", dtype=torch.bfloat16)
                         for k in tensors.keys()}
            tr.load_state_dict(convert_wan_transformer_to_diffusers(state), assign=True, strict=True)
            return tr.eval().requires_grad_(False).to("cuda")

        import sys
        sys.path.insert(0, "/opt")
        from genflow_sage.core import sageattn_qk_int8_pv_fp8_cuda_sm90
        from diffusers.models.attention_dispatch import AttentionBackendName, _HUB_KERNELS_REGISTRY
        backend = AttentionBackendName.SAGE_HUB
        _HUB_KERNELS_REGISTRY[backend].kernel_fn = sageattn_qk_int8_pv_fp8_cuda_sm90
        high, low = expert("high"), expert("low")
        # Only use the Hopper kernel for long self-attention sequences.
        for transformer in (high, low):
            for block in transformer.blocks:
                block.attn1.processor._attention_backend = backend
        vae = AutoencoderKLWan.from_pretrained("/cache/base/vae", torch_dtype=torch.bfloat16).to("cuda")
        encoder = UMT5EncoderModel.from_pretrained("/cache/base/text_encoder", dtype=torch.bfloat16,
                                                  device_map={"": "cuda"})
        tokenizer = AutoTokenizer.from_pretrained("/cache/base/tokenizer")
        # LightX2V WanStepDistillScheduler uses Euler flow at 1000, 750, 500, 250
        # before shift, then 0. The threshold splits those into two steps per expert.
        scheduler = FlowMatchEulerDiscreteScheduler(shift=5.0)
        scheduler.sigma_min = 0.25
        scheduler.set_timesteps(4)
        torch.testing.assert_close(scheduler.sigmas.cpu(), torch.tensor([1., .9375, 5/6, .625, 0.]))
        self.pipe = WanImageToVideoPipeline(tokenizer=tokenizer, text_encoder=encoder,
                                           vae=vae, transformer=high, transformer_2=low,
                                           scheduler=scheduler, boundary_ratio=0.9)
        self.pipe.set_progress_bar_config(disable=True)
        torch.cuda.synchronize()
        self.load_seconds = round(monotonic() - start, 3)
        self.sequence = 0
        print("Wan ready in", self.load_seconds, "seconds", flush=True)

    @modal.method()
    def generate(self, image: bytes, prompt: str):
        from time import monotonic
        start = monotonic()
        from hashlib import sha256
        from io import BytesIO
        from pathlib import Path
        from tempfile import TemporaryDirectory
        from PIL import Image, ImageOps
        import imageio_ffmpeg
        import numpy as np
        import torch

        if not 0 < len(image) <= 32 * 1024**2 or not 0 < len(prompt.strip()) <= 4000:
            raise ValueError("Expected a reference frame and motion prompt")
        frame = Image.open(BytesIO(image), formats=("PNG", "JPEG", "WEBP"))
        if frame.width * frame.height > 32000000:
            raise ValueError("Reference too large")
        frame = ImageOps.fit(ImageOps.exif_transpose(frame).convert("RGB"), (1280, 720),
                             method=Image.Resampling.LANCZOS)
        seed = int(sha256(image + prompt.encode()).hexdigest()[:8], 16)
        self.sequence += 1
        torch.cuda.reset_peak_memory_stats()
        with torch.inference_mode():
            frames = self.pipe(image=frame, prompt=prompt, height=720, width=1280,
                               num_frames=81, num_inference_steps=4,
                               guidance_scale=1.0, guidance_scale_2=1.0,
                               generator=torch.Generator(device="cuda").manual_seed(seed),
                               output_type="np").frames[0]
        torch.cuda.synchronize()
        infer = monotonic() - start
        if frames.shape != (81, 720, 1280, 3) or not np.isfinite(frames).all():
            raise RuntimeError("Invalid result from Wan")
        with TemporaryDirectory() as tmp:
            target = Path(tmp) / "video.mp4"
            writer = imageio_ffmpeg.write_frames(str(target), (1280, 720), fps=16, codec="libx264",
                       quality=None, output_params=["-crf", "16", "-preset", "fast", "-movflags", "+faststart"])
            writer.send(None)
            try:
                for frame in frames:
                    writer.send(np.ascontiguousarray(np.rint(frame * 255).clip(0, 255), dtype=np.uint8))
            finally:
                writer.close()
            video = target.read_bytes()
        stats = dict(seed=seed, frames=81, fps=16, gpu=torch.cuda.get_device_name(),
                     sequence=self.sequence, load_seconds=self.load_seconds,
                     inference_seconds=round(infer, 3), wall_seconds=round(monotonic()-start, 3),
                     peak_gib=round(torch.cuda.max_memory_allocated()/1024**3, 2))
        # Commit the full payload before acknowledging success. The call result
        # stays small, even for clips above the SDK inline payload limit.
        target = Path("/output") / (modal.current_function_call_id() + ".mp4")
        target.write_bytes(video)
        results.commit()
        stats["wall_seconds"] = round(monotonic() - start, 3)
        print("Wan job", stats, flush=True)
        return {"sha256": sha256(video).hexdigest(), "stats": stats}
