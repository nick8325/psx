import machine, basics, eventqueue, irq, gpu, savestates, cdrom, timer, cpu
import rasteriser except Rectangle
import std/os
import std/[monotimes, options, heapqueue, tables, algorithm]
import raylib
import rlgl
import std/strformat
import imguin/[simple, cimgui]
import rlimgui

proc glBlendColor(r, g, b, a: float) {.header: "GL/gl.h", importc: "glBlendColor".}

initWindow(1024, 1024, "PSX Emulator")
rlImGuiSetup(true)
setExitKey(KeyboardKey.Null)
setWindowMinSize(512, 512)
setWindowState(flags(WindowResizable))

let
  vramImage = WeakImage(Image(data: addr vram, width: 1024, height: 512, mipmaps: 1, format: UncompressedR8g8b8a8))
  vramTexture = loadTextureFromImage(vramImage.Image)

var
  showVRam: bool = false
  fastForward: bool = true
  displayImage: Image
  displayTexture: raylib.Texture

proc updateTexture(texture: raylib.Texture, image: Image) =
  updateTexture(texture, cast[ptr UncheckedArray[raylib.Color]](image.data).toOpenArray(0, image.width*image.height-1))

proc resizeDisplay(width, height: int32) =
  displayImage = genImageColor(width, height, Black)
  displayTexture = loadTextureFromImage(displayImage)

resizeDisplay(1, 1)

var prevClocks: MonoTime = getMonoTime()
eventqueue.events.every(proc: int64 = clockRate, "rate") do():
  let clocks: MonoTime = getMonoTime()
  #echo fmt"{(clocks.ticks-prevClocks.ticks).float/1000000000}s to simulate one second"
  prevClocks = clocks

eventqueue.events.every(proc: int64 = clockRate, "dump ram") do():
  dumpRAM("ram")

if paramCount() >= 1:
  assert loadEXE(readFile(paramStr(1)))

var state: State = save()

var lastFrameTime = getMonoTime()

eventqueue.events.every(proc: int64 = clockRate, "histogram") do():
  var heap: HeapQueue[tuple[count: int, pc: word]]
  var total: int = 0
  for pc, count in histogram.pairs:
    total += count
    heap.push((count: count, pc: pc))
    if heap.len > 20:
      discard heap.pop()
  histogram.clear()
  var sorted: seq[tuple[count: int, pc: word]]
  while heap.len > 0:
    sorted.add heap.pop()
  sorted.reverse()

#  echo "Histogram:"
#  for pair in sorted:
#    let freq = float(pair.count) / float(total)
#    echo fmt"  {pair.pc:8x}: {freq*100:.2f}% ({pair.count} times)"
#  echo ""

var showDemo = false
var showMenu = false

#discard igCreateContext(nil)
#defer: igDestroyContext(nil)
igStyleColorsClassic(nil)

while not windowShouldClose():
  if isKeyPressed(KeyboardKey.S):
    echo "saving"
    state = save()

  if isKeyPressed(KeyboardKey.L):
    echo "loading"
    load(state)

  if isKeyPressed(KeyboardKey.I):
    echo "triggering IRQs"
    for irq in 0..10:
      irqs.signal(irq)

  if isKeyPressed(KeyboardKey.C):
    echo dumpCDROM()

  if isKeyPressed(KeyboardKey.V):
    showVRam = not showVRam

  if isKeyPressed(KeyboardKey.W):
    fastForward = not fastForward

  if isKeyPressed(KeyboardKey.T):
    timerDebug = not timerDebug

  if isKeyPressed(KeyboardKey.SPACE):
    paused = false

  if isKeyPressed(KeyboardKey.P):
    pauseOnPrimitive = not pauseOnPrimitive
    paused = false

  if isKeyPressed(KeyboardKey.M):
    showMenu = not showMenu

  if isKeyPressed(KeyboardKey.D):
    showDemo = not showDemo

  # TODO: this seems to be running slow. Clean up the vblank handling.
  setTargetFPS(refreshRate[region].int32)
  runSystem(nextVBlankDelta())
  runSystem(vblankClocks())

  if screenWidth() != displayImage.width or screenHeight() != displayImage.height:
    resizeDisplay(screenWidth().int32, screenHeight().int32)

  let lines = renderedLines()
  let area = displayArea()

  for i in 0 ..< screenHeight():
    for j in 0 ..< screenWidth():
      let pixel = gpu.display[i][j]
      imageDrawPixel(displayImage, j.int32, i.int32, raylib.Color(r: pixel.red.uint8, g: pixel.green.uint8, b: pixel.blue.uint8, a: 255))

  let time = getMonoTime()
  lastFrameTime = time

  beginDrawing()
  drawRectangle(0, 0, getScreenWidth(), getScreenHeight(), Black)
  let texture =
    if showVRam: addr vramTexture else: addr displayTexture
  let image =
    if showVRam: cast[ptr Image](addr vramImage) else: addr displayImage
  updateTexture(texture[], image[])
  let sourceRect = Rectangle(x: 0, y: 0, width: texture[].width.float32, height: texture[].height.float32)
  let scaleX = getScreenWidth().float32 / texture[].width.float32
  let scaleY = getScreenHeight().float32 / texture[].height.float32
  let scale = min(scaleX, scaleY)
  let offsetX = (scaleX - scale) * 0.5 * texture[].width.float32
  let offsetY = (scaleY - scale) * 0.5 * texture[].height.float32
  let destRect = Rectangle(x: offsetX, y: offsetY, width: scale * texture[].width.float32, height: scale * texture[].height.float32)
  setBlendFactorsSeparate(One, Zero, ConstantColor, Zero, FuncAdd, FuncAdd)
  glBlendColor(0, 0, 0, 1)
  blendMode(CustomSeparate):
    drawTexture(texture[], sourceRect, destRect, Vector2(x: 0, y: 0), 0, White)

  rlImGuiBegin()
  #igNewFrame()

  if showDemo:
    igShowDemoWindow(addr showDemo)
  if showMenu:
    if igBeginMainMenuBar():
      if igBeginMenu("Options", true):
        discard igMenuItem("Pause", "p", addr paused, true)
        discard igMenuItem("Fast forward", "w", addr fastForward, true)
        discard igMenuItem("Debug timers", "t", addr timerDebug, true)
        discard igMenuItem("Show VRAM", "v", addr showVram, true)
        discard igMenuItem("Show Dear ImGui demo", "d", addr showDemo, true)
        igEndMenu()
      igEndMainMenuBar()

  #igRender()
  rlImGuiEnd()
  endDrawing()
  echo $getFPS()

rlImGuiShutdown()
closeWindow()
