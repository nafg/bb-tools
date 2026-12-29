package conversecore

class GpuReturnTest extends munit.FunSuite:
  val now = 1_000_000.0

  test("a server on the CPU moves once the GPU has room and it has been quiet a minute"):
    assert(GpuReturn.due("cpu", gpuFits = true, lastUseAt = now - 60_000, now = now))

  test("not while it is speaking a reply"):
    assert(!GpuReturn.due("cpu", gpuFits = true, lastUseAt = now - 5_000, now = now))

  test("not while the GPU is short"):
    assert(!GpuReturn.due("cpu", gpuFits = false, lastUseAt = now - 600_000, now = now))

  test("not when already on the GPU"):
    assert(!GpuReturn.due("cuda", gpuFits = true, lastUseAt = now - 600_000, now = now))

  test("not when it was never used"):
    assert(!GpuReturn.due("cpu", gpuFits = true, lastUseAt = 0, now = now))
