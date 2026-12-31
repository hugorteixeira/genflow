"""Populate the dedicated Genflow Wan volume once, on CPU, before deployment."""
import modal

app = modal.App("genflow-wan-prepare-720p-v1")
volume = modal.Volume.from_name("genflow-wan-i2v-720p-v1", create_if_missing=True, version=2)
image = (modal.Image.debian_slim(python_version="3.11")
         .pip_install("huggingface_hub==0.36.0", "hf_xet==1.2.0")
         .env({"HF_HUB_DOWNLOAD_TIMEOUT": "180", "HF_HUB_DISABLE_PROGRESS_BARS": "1",
               "HF_HUB_DISABLE_TELEMETRY": "1", "HF_HOME": "/tmp/hf"}))
sources = (
    ("base", "Wan-AI/Wan2.2-I2V-A14B-Diffusers", "596658fd9ca6b7b71d5057529bbf319ecbc61d74",
     ["tokenizer/*", "text_encoder/*", "vae/*", "transformer/config.json",
      "transformer_2/config.json", "scheduler/scheduler_config.json", "model_index.json"]),
    ("wan", "lightx2v/Wan2.2-Distill-Models", "52699089e1dac804cbedd2400d0d2aea969577de",
     ["wan2.2_i2v_A14b_" + level + "_noise_lightx2v_4step_720p_260412.safetensors"
      for level in ("high", "low")]),
)


@app.function(image=image, volumes={"/cache": volume}, cpu=4, memory=12288,
              timeout=2400, retries=0, scaledown_window=2)
def prepare():
    from fnmatch import fnmatchcase
    import json
    from pathlib import Path
    from huggingface_hub import HfApi, snapshot_download

    receipt = {}
    for folder, repo, revision, patterns in sources:
        root = Path("/cache", folder)
        details = HfApi().model_info(repo, revision=revision, files_metadata=True)
        files = {f.rfilename: f.size for f in details.siblings
                 if any(fnmatchcase(f.rfilename, p) for p in patterns)}
        if not all(any(fnmatchcase(name, p) for name in files) for p in patterns):
            raise RuntimeError("Missing files for " + repo)
        print("Preparing", folder, len(files), sum(files.values()), flush=True)
        snapshot_download(repo, revision=revision, local_dir=root,
                          allow_patterns=list(files), max_workers=4)
        for name, size in files.items():
            if (root / name).stat().st_size != size:
                raise RuntimeError("Incomplete download of " + name)
        receipt[folder] = {"revision": revision, "files": files}
        volume.commit()
    Path("/cache/ready.json").write_text(json.dumps(receipt))
    volume.commit()
    return "Genflow Wan 720p weights ready"


@app.local_entrypoint()
def main():
    print(prepare.remote())
