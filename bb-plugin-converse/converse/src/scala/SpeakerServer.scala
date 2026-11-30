package converse

/** The local speaker-recognition service the plugin starts on demand: NeMo's
  * TitaNet-small through sherpa-onnx, on the CPU, run by `uv` with its
  * dependencies declared inline (PEP 723). It cuts a recording into 3 s
  * windows a second apart, plus one ending where the recording ends, and
  * describes each by its loudness and a speaker embedding.
  *
  * In the stored recordings TitaNet-small told background talk from the
  * user's speech where loudness did not, and an embedding of 3 s took about
  * 30 ms on two CPU threads. The model is 40 MB, downloaded on the first
  * start.
  *
  * Endpoints, each taking the recording as `file`:
  *  - `/v1/speaker/embeddings`: each window's embedding, for building a
  *    voice profile;
  *  - `/v1/speaker/match`: each window's cosine similarity to `profile`, a
  *    JSON array (the profile's unit vector);
  *  - `/v1/speaker/cut`: the recording with only the `keep` spans, a JSON
  *    array of `[start, end]` seconds, as 16 kHz mono WAV.
  */
private object SpeakerServer:
  val Port = 8793

  /** Where the script is written on the host before it is started. */
  val ScriptRelativePath = ".cache/bb-converse/speaker_server.py"

  def startCommand(home: String): String =
    s"uv run --script $home/$ScriptRelativePath --port $Port --version $Version"

  def url(path: String): String = s"http://127.0.0.1:$Port$path"

  val Script: String =
    """# /// script
      |# requires-python = ">=3.12"
      |# dependencies = [
      |#   "sherpa-onnx",
      |#   "numpy",
      |#   "fastapi",
      |#   "uvicorn",
      |#   "python-multipart",
      |# ]
      |# ///
      |import argparse
      |import io
      |import json
      |import os
      |import subprocess
      |import threading
      |import urllib.request
      |import wave
      |
      |import numpy as np
      |import sherpa_onnx
      |import uvicorn
      |from fastapi import FastAPI, Form, HTTPException, UploadFile
      |from fastapi.responses import Response
      |
      |parser = argparse.ArgumentParser()
      |parser.add_argument("--port", type=int, required=True)
      |parser.add_argument("--version", required=True)
      |args = parser.parse_args()
      |
      |MODEL_URL = ("https://github.com/k2-fsa/sherpa-onnx/releases/download/"
      |             "speaker-recongition-models/nemo_en_titanet_small.onnx")
      |model_path = os.path.expanduser("~/.cache/bb-converse/models/nemo_en_titanet_small.onnx")
      |if not os.path.exists(model_path):
      |    os.makedirs(os.path.dirname(model_path), exist_ok=True)
      |    print(f"downloading {MODEL_URL}", flush=True)
      |    urllib.request.urlretrieve(MODEL_URL, model_path + ".part")
      |    os.replace(model_path + ".part", model_path)
      |extractor = sherpa_onnx.SpeakerEmbeddingExtractor(
      |    sherpa_onnx.SpeakerEmbeddingExtractorConfig(model=model_path, num_threads=2))
      |print("loaded TitaNet-small", flush=True)
      |
      |SAMPLE_RATE = 16000
      |WINDOW = 3 * SAMPLE_RATE
      |HOP = SAMPLE_RATE
      |# TitaNet's ONNX export fails on some lengths that are not a multiple of
      |# a tenth of a second.
      |STEP = SAMPLE_RATE // 10
      |
      |
      |def decode(file):
      |    decoded = subprocess.run(
      |        ["ffmpeg", "-nostdin", "-loglevel", "error", "-i", "pipe:0",
      |         "-ac", "1", "-ar", str(SAMPLE_RATE), "-f", "f32le", "pipe:1"],
      |        input=file.file.read(),
      |        capture_output=True,
      |    )
      |    if decoded.returncode != 0:
      |        raise HTTPException(400, f"could not decode the audio: {decoded.stderr.decode().strip()}")
      |    return np.frombuffer(decoded.stdout, dtype=np.float32)
      |
      |
      |def spans(length):
      |    if length <= WINDOW:
      |        return [(0, length)]
      |    found = [(start, start + WINDOW) for start in range(0, length - WINDOW + 1, HOP)]
      |    if found[-1][1] < length:
      |        found.append((length - WINDOW, length))
      |    return found
      |
      |
      |embedding_lock = threading.Lock()
      |
      |
      |def embed(samples):
      |    samples = samples[: len(samples) // STEP * STEP]
      |    with embedding_lock:
      |        stream = extractor.create_stream()
      |        stream.accept_waveform(SAMPLE_RATE, samples)
      |        stream.input_finished()
      |        vector = np.array(extractor.compute(stream))
      |    return vector / np.linalg.norm(vector)
      |
      |
      |def windows(audio):
      |    for start, end in spans(len(audio)):
      |        samples = audio[start:end]
      |        if len(samples) < STEP * 5:
      |            continue
      |        dbfs = 20 * np.log10(np.sqrt(float((samples ** 2).mean())) + 1e-9)
      |        yield start / SAMPLE_RATE, end / SAMPLE_RATE, round(float(dbfs), 1), embed(samples)
      |
      |
      |app = FastAPI()
      |
      |
      |# Plain defs run in worker threads, so /version answers during a long job.
      |@app.post("/v1/speaker/embeddings")
      |def embeddings(file: UploadFile):
      |    audio = decode(file)
      |    return {
      |        "duration": len(audio) / SAMPLE_RATE,
      |        "windows": [{"start": s, "end": e, "dbfs": d, "embedding": [round(float(x), 5) for x in v]}
      |                    for s, e, d, v in windows(audio)],
      |    }
      |
      |
      |@app.post("/v1/speaker/match")
      |def match(file: UploadFile, profile: str = Form(...)):
      |    vector = np.array(json.loads(profile), dtype=np.float64)
      |    audio = decode(file)
      |    return {
      |        "duration": len(audio) / SAMPLE_RATE,
      |        "windows": [{"start": s, "end": e, "dbfs": d, "match": round(float(v @ vector), 3)}
      |                    for s, e, d, v in windows(audio)],
      |    }
      |
      |
      |@app.post("/v1/speaker/cut")
      |def cut(file: UploadFile, keep: str = Form(...)):
      |    audio = decode(file)
      |    kept = np.concatenate([audio[int(s * SAMPLE_RATE):int(e * SAMPLE_RATE)] for s, e in json.loads(keep)] or [audio[:0]])
      |    out = io.BytesIO()
      |    with wave.open(out, "wb") as wav:
      |        wav.setnchannels(1)
      |        wav.setsampwidth(2)
      |        wav.setframerate(SAMPLE_RATE)
      |        wav.writeframes((np.clip(kept, -1, 1) * 32767).astype("<i2").tobytes())
      |    return Response(out.getvalue(), media_type="audio/wav")
      |
      |
      |@app.get("/version")
      |def version():
      |    return {"version": args.version}
      |
      |
      |uvicorn.run(app, host="127.0.0.1", port=args.port)
      |""".stripMargin

  /** Identifies this script, so a running server started from an earlier one
    * is recognized and replaced.
    */
  lazy val Version: String = Script.hashCode.toHexString
