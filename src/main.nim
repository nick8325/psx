import sdl3_nim
import machine, rasteriser, basics, eventqueue, irq, gpu, savestates, cdrom, timer, cpu
import std/os
import std/[monotimes, options, heapqueue, tables, algorithm]
#import std/strformat
import imguin/[simple, cimgui, impl_sdl3, impl_sdlrenderer3]

template check(x: bool): untyped =
  if not x:
    echo $SDL_GetError()
    assert false

template check[T](x: ptr[T]): untyped =
  block:
    if x == nil:
      echo $SDL_GetError()
      assert false
    x

check SDL_Init(0xffffffffu32)

var
  window: ptr SDL_Window
  render: ptr SDL_Renderer

check SDL_CreateWindowAndRenderer("PSX Emulator", 1024, 768, SDL_WINDOW_OPENGL, addr window, addr render)

let
  pixelFormat = SDL_GetPixelFormatForMasks(32, 0xff, 0xff00u32, 0xff0000u32, 0)

assert pixelFormat != SDL_PIXELFORMAT_UNKNOWN

let
  surface = check SDL_CreateSurfaceFrom(1024, 512, pixelFormat, addr vram, 1024*4)

var
  pixel: Pixel
  pixelSurface = check SDL_CreateSurfaceFrom(1, 1, pixelFormat, addr pixel, 4)

var
  width, height: int
  display: ptr SDL_Surface = nil
  showVRam: bool = false
  fastForward: bool = true

proc resizeDisplay: bool =
  let newWidth = screenWidth()
  let newHeight = screenHeight()

  if width != newWidth or height != newHeight or display == nil:
    width = newWidth
    height = newHeight
    if display != nil: SDL_DestroySurface(display)
    display = SDL_CreateSurface(width.int32, height.int32, pixelFormat)
    result = true
  else:
    result = false

discard resizeDisplay()

var
  evt: SDL_Event
  runGame = true

#var fps: FpsManager
#initFramerate(addr fps)
#discard setFramerate(addr fps, refreshRate[region].uint32)

func rampVal(i: int): int =
  const
    midpoint = 64
    midval = 128*256
    endpoint = 256
    endval = 256*256

  if i < midpoint:
    i * midval div midpoint
  else:
    midval + (i - midpoint) * (endval - midval) div (endpoint - midpoint)

var ramp: array[256, uint16]
for i in 0..<256: ramp[i] = rampVal(i).uint16
#discard window.setGammaRamp(addr ramp[0], addr ramp[0], addr ramp[0])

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
discard igCreateContext(nil)
#defer: igDestroyContext(nil)

doAssert ImGui_ImplSdlRenderer3_Init(cast[ptr SdlRenderer](render))
#defer: ImGui_ImplOpenGL3_Shutdown()

doAssert ImGui_ImplSdl3_InitForSDLRenderer(cast[ptr SdlWindow](window), cast[ptr SdlRenderer](render))
#defer: ImGui_ImplSDL2_Shutdown()

igStyleColorsClassic(nil)

while runGame:
  while SDL_PollEvent(addr evt):
    ImGui_ImplSDL3_ProcessEvent(cast[ptr SdlEvent](addr evt))
    if SDL_EventType(evt.type_field) == SDL_EVENT_QUIT:
      runGame = false
      break
    elif SDL_EventType(evt.type_field) == SDL_EVENT_KEYDOWN:
      case evt.key.key
      of SDLK_S:
        echo "saving"
        state = save()

      of SDLK_L:
        echo "loading"
        load(state)

      of SDLK_I:
        echo "triggering IRQs"
        for irq in 0..10:
          irqs.signal(irq)

      of SDLK_C:
        echo dumpCDROM()

      of SDLK_V:
        showVRam = not showVRam

      of SDLK_W:
        fastForward = not fastForward

      of SDLK_T:
        timerDebug = not timerDebug

      of SDLK_SPACE:
        paused = false

      of SDLK_P:
        pauseOnPrimitive = not pauseOnPrimitive
        paused = false

      of SDLK_M:
        showMenu = not showMenu

      of SDLK_D:
        showDemo = not showDemo

      else:
        echo "unknown key"

  ImGui_ImplSdlRenderer3_NewFrame()
  ImGui_ImplSdl3_NewFrame()
  igNewFrame()

  if showDemo:
    igShowDemoWindow(addr showDemo)
  if showMenu:
    if igBeginMainMenuBar():
      if igBeginMenu("Options", true):
        discard igMenuItemBoolPtr("Pause", "p", addr paused, true)
        discard igMenuItemBoolPtr("Fast forward", "w", addr fastForward, true)
        discard igMenuItemBoolPtr("Debug timers", "t", addr timerDebug, true)
        discard igMenuItemBoolPtr("Show VRAM", "v", addr showVram, true)
        discard igMenuItemBoolPtr("Show Dear ImGui demo", "d", addr showDemo, true)
        igEndMenu()
      igEndMainMenuBar()

  # TODO: this seems to be running slow. Clean up the vblank handling.
  runSystem(nextVBlankDelta())
  runSystem(vblankClocks())

  #if getFramerate(addr fps) != refreshRate[region].cint:
  #  check setFramerate(addr fps, refreshRate[region].uint32)
  #if not fastForward: check framerateDelay(addr fps)

  let resized = resizeDisplay()
  let lines =
    if resized: none(bool)
    else: renderedLines()
  let area = displayArea()

  for i in 0..<height:
    let shouldDraw =
      if lines.isNone(): true
      else: lines.get.int == i mod 2
    if shouldDraw:
      if displayAreaDepth() == Depth15 or showVram:
        var srcRect = SDL_Rect(x: area.x1.cint, y: (area.y1 + i).cint, w: width.cint, h: 1)
        var destRect = SDL_Rect(x: 0, y: i.cint, w: width.cint, h: 1)
        check SDL_BlitSurface(surface, addr(srcRect), display, addr(destRect))
      else:
        # 24-bit - we can't easily blit, but have to copy one by one
        for j in 0..<width:
          pixel = getPixel24(area.x1, j, area.y1 + i)
          var srcRect = SDL_Rect(x: 0, y: 0, w: width.cint, h: 1)
          var destRect = SDL_Rect(x: j.cint, y: i.cint, w: 1, h: 1)
          check SDL_BlitSurface(pixelSurface, addr(srcRect), display, addr(destRect))

  let time = getMonoTime()
  lastFrameTime = time
  let texture = check SDL_CreateTextureFromSurface(render, if showVRam: surface else: display)
#  check render.setLogicalSize(if showVRam: 1024 else: width, if showVRam: 512 else: height)
  check SDL_SetRenderDrawColor(render, 0, 0, 0, 255)
  check SDL_RenderClear(render)
  if displayEnabled() or showVRam:
    check SDL_RenderTexture(render, texture, nil, nil)
  SDL_DestroyTexture(texture)

  igRender()
  ImGui_ImplSdlRenderer3_RenderDrawData(cast[ptr impl_sdlrenderer3.ImDrawData](igGetDrawData()), render)
  SDL_RenderPresent(render)

SDL_DestroyRenderer(render)
SDL_DestroyWindow(window)
