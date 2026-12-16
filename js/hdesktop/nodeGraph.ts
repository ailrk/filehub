/*
 * Node graph — types, runtime, ports, cables, and orchestrator.
 */

import type { CableEnds } from '../workspace/doc.js'

// ---------------------------------------------------------------------------
// Types
// ---------------------------------------------------------------------------

export interface NodeFileData   { kind: 'file';   value: { path: string; name: string; mime: string } }
export interface NodeTextData   { kind: 'text';   value: string }
export interface NodeBufferData { kind: 'buffer'; value: ArrayBuffer }
export interface NodeStreamData { kind: 'stream'; value: ReadableStream<Uint8Array> }
/**
 * JSON, with what it is: `type` names its shape, e.g. 'runner.input'. Outputs
 * declare it (output.type) and the graph stamps it on what they emit; inputs
 * may say which types they expect (NodePortDef.types). Names: "<plugin>.<what>".
 */
export interface NodeJsonData   { kind: 'json';   value: unknown; type?: string }
export interface NodeSignalData { kind: 'signal'; value?: unknown }

export type NodeData =
  | NodeFileData
  | NodeTextData
  | NodeBufferData
  | NodeStreamData
  | NodeJsonData
  | NodeSignalData

export type NodeDataKind = NodeData['kind']

export type InputHandler = (data: NodeData) => Promise<NodeData | null>

export interface NodeInputPort {
  on(portName: string, handler: InputHandler): void
}

export interface NodeOutputPort {
  emit(data: NodeData): void
}

export interface NodePortDef {
  name: string
  accepts?: NodeDataKind[]
  /** For JSON: the types this input expects (none: any JSON). Other types can still be wired; the cable says so. */
  types?: string[]
}

export interface NodePluginDef {
  inputs?: NodePortDef[]
  /** What the output emits; for JSON, `type` says which JSON (see NodeJsonData). */
  output?: { produces?: NodeDataKind; type?: string }
  run(inputs: NodeInputPort, output: NodeOutputPort, ui: any): void
}

// ---------------------------------------------------------------------------
// Runtime
// ---------------------------------------------------------------------------

interface NodeEntry {
  inputHandlers: Map<string, InputHandler>
  hasOutput: boolean
}

interface Cable {
  id: string
  fromWindowId: string
  toWindowId: string
  toPortName: string
}

const nodes  = new Map<string, NodeEntry>()
const cables = new Map<string, Cable>()
let   cableCounter = 0
let   _cableChangedCb: (() => void) | null = null

/** Called when the user connects or removes a cable (not when code does). */
export function onCableChangedListener(cb: () => void): void { _cableChangedCb = cb }

function registerNode(windowId: string, hasOutput: boolean): void {
  nodes.set(windowId, { inputHandlers: new Map(), hasOutput })
}

function unregisterNode(windowId: string): void {
  nodes.delete(windowId)
  for (const [id, c] of cables) {
    if (c.fromWindowId === windowId || c.toWindowId === windowId) {
      cables.delete(id)
    }
  }
}

function registerInputHandler(windowId: string, portName: string, handler: InputHandler): void {
  nodes.get(windowId)?.inputHandlers.set(portName, handler)
}

function connect(fromWindowId: string, toWindowId: string, toPortName: string): string {
  const id = 'cable-' + (++cableCounter)
  cables.set(id, { id, fromWindowId, toWindowId, toPortName })
  return id
}

function disconnect(cableId: string): void {
  cables.delete(cableId)
}

function getCablesFrom(windowId: string): Cable[] {
  return [...cables.values()].filter(c => c.fromWindowId === windowId)
}

function getCablesTo(windowId: string): Cable[] {
  return [...cables.values()].filter(c => c.toWindowId === windowId)
}

function runtimeEmit(fromWindowId: string, data: NodeData): void {
  for (const c of getCablesFrom(fromWindowId)) deliver(c, data, new Set([fromWindowId]))
}

function deliver(cable: Cable, data: NodeData, visited: Set<string>): void {
  const handler = nodes.get(cable.toWindowId)?.inputHandlers.get(cable.toPortName)
  if (!handler) return

  Promise.resolve(handler(data)).then(result => {
    if (result === null || visited.has(cable.toWindowId)) return
    const nextVisited = new Set(visited)
    nextVisited.add(cable.toWindowId)
    for (const next of getCablesFrom(cable.toWindowId)) deliver(next, result, nextVisited)
  })
}

// ---------------------------------------------------------------------------
// Ports
// ---------------------------------------------------------------------------

const TITLEBAR_H = 37
const SOCKET_D   = 14
const INPUT_GAP  = 28

interface PortRecord {
  el:         HTMLElement
  windowId:   string
  kind:       'input' | 'output'
  portName: string
  placed:     boolean
  // input: kinds this port takes (undefined = anything)
  // output: kind this window emits (undefined = unknown)
  accepts?:   NodeDataKind[]
  produces?:  NodeDataKind
  // JSON types: an output's declared type; an input's expected ones (undefined = any)
  jsonType?:  string
  jsonTypes?: string[]
}

// A cable may connect an output to an input only if the input accepts what the
// output produces. Either side left undeclared means "don't know", so allow it.
function isCompatible(produces: NodeDataKind | undefined, accepts: NodeDataKind[] | undefined): boolean {
  if (!produces || !accepts || accepts.length === 0) return true
  return accepts.includes(produces)
}

/**
 * What a port or cable carries, for its colour (CSS class `kind-<kind>`) and
 * tooltip. 'any' is a side that didn't declare a kind; an input that takes
 * several kinds is 'mixed'.
 */
type ShownKind = NodeDataKind | 'any' | 'mixed'

function inputKind(accepts: NodeDataKind[] | undefined): ShownKind {
  if (!accepts || accepts.length === 0) return 'any'
  return accepts.length === 1 ? accepts[0] : 'mixed'
}

/** A cable carries what its output produces; failing that, what its input takes. */
function cableKind(produces: NodeDataKind | undefined, accepts: NodeDataKind[] | undefined): ShownKind {
  if (produces) return produces
  const k = inputKind(accepts)
  return k === 'mixed' ? 'any' : k
}

function setKind(el: Element, kind: ShownKind): void {
  for (const c of [...el.classList]) if (c.startsWith('kind-')) el.classList.remove(c)
  el.classList.add(`kind-${kind}`)
}

const portRegistry   = new Map<string, PortRecord[]>()
const windowVisible  = new Map<string, boolean>()   // false = workspace-hidden
const windowEls      = new Map<string, HTMLElement>()

/**
 * Where a minimised window's ports go: its taskbar chip, given by the
 * workspace (see setDockLookup). Null means the window itself.
 */
let dockOf: (windowId: string) => HTMLElement | null = () => null

/** Tell the graph where minimised windows are docked. */
export function setDockLookup(f: (windowId: string) => HTMLElement | null): void { dockOf = f }

/** Re-place one window's ports and cables (e.g. it was minimised), or every window's. */
export function relayout(windowId?: string): void {
  for (const id of windowId ? [windowId] : [...portRegistry.keys()]) {
    placeAll(id)
    redrawForWindow(id)
  }
}

function portRegisterWindow(
  windowId:  string,
  winEl:     HTMLElement,
  inputs:    NodePortDef[],
  output:    NodePluginDef['output'],
  onMoved:   () => void,
): void {
  const records: PortRecord[] = []

  if (output) {
    const el = makePortEl('output', windowId, '')
    setKind(el, output.produces ?? 'any')
    el.title = `output: ${output.produces ?? 'any'}${output.type ? ` (${output.type})` : ''}`
    document.body.appendChild(el)
    records.push({ el, windowId, kind: 'output', portName: '', placed: false, produces: output.produces, jsonType: output.type })
  }

  inputs.forEach(def => {
    const el = makePortEl('input', windowId, def.name)
    setKind(el, inputKind(def.accepts))
    el.title = `${def.name}: ${def.accepts?.length ? def.accepts.join(' | ') : 'any'}${def.types?.length ? ` (${def.types.join(' | ')})` : ''}`
    document.body.appendChild(el)
    records.push({ el, windowId, kind: 'input', portName: def.name, placed: false, accepts: def.accepts, jsonTypes: def.types })
  })

  portRegistry.set(windowId, records)
  windowEls.set(windowId, winEl)
  placeAll(windowId)

  const ro = new ResizeObserver(() => { placeAll(windowId); onMoved() })
  ro.observe(winEl)
  winEl.addEventListener('filehub:windowmoved', () => { placeAll(windowId); onMoved() })
}

function portUnregisterWindow(windowId: string): void {
  portRegistry.get(windowId)?.forEach(r => r.el.remove())
  portRegistry.delete(windowId)
  windowVisible.delete(windowId)
  windowEls.delete(windowId)
}

function placeAll(windowId: string): void {
  const recs  = portRegistry.get(windowId)
  const winEl = windowEls.get(windowId)
  if (!recs || !winEl) return
  const dock = dockOf(windowId)
  for (const r of recs) r.el.classList.toggle('node-port-docked', !!dock)
  if (dock) { placeDocked(windowId, recs, dock); return }
  // Mid-animation (e.g. restoring from the taskbar) the rect is wrong: place once it ends.
  const running = winEl.getAnimations().filter(a => a.playState === 'running')
  if (running.length > 0) {
    Promise.all(running.map(a => a.finished)).then(() => relayout(windowId), () => relayout(windowId))
    return
  }
  const rect = winEl.getBoundingClientRect()
  if (rect.width === 0 && rect.height === 0) return
  const zIndex = String((parseInt(winEl.style.zIndex) || 800) - 1)
  let inputIdx = 0
  for (const r of recs) {
    r.el.style.zIndex = zIndex
    r.placed = true
    r.el.style.visibility = (windowVisible.get(windowId) !== false) ? '' : 'hidden'
    if (r.kind === 'output') {
      const cx = rect.right
      const cy = rect.top + TITLEBAR_H / 2
      r.el.style.left = (cx - SOCKET_D / 2) + 'px'
      r.el.style.top  = (cy - SOCKET_D / 2) + 'px'
    } else {
      const cx = rect.left
      const cy = rect.top + TITLEBAR_H + inputIdx * INPUT_GAP + INPUT_GAP / 2
      r.el.style.left = (cx - SOCKET_D / 2) + 'px'
      r.el.style.top  = (cy - SOCKET_D / 2) + 'px'
      inputIdx++
    }
  }
}

/**
 * Ports of a minimised window, along the top edge of its taskbar chip: the
 * inputs spread over the left part, the output near the right end. Above the
 * taskbar, below windows. Cables reach them from above (see redrawCable).
 */
const DOCKED_Z = '760'
function placeDocked(windowId: string, recs: PortRecord[], chip: HTMLElement): void {
  const rect = chip.getBoundingClientRect()
  const visible = windowVisible.get(windowId) !== false && rect.width > 0
  const inputs = recs.filter(r => r.kind === 'input')
  const d = SOCKET_D * 0.7
  for (const r of recs) {
    r.el.style.zIndex = DOCKED_Z
    r.placed = true
    r.el.style.visibility = visible ? '' : 'hidden'
    const i  = inputs.indexOf(r)
    const cx = r.kind === 'output'
      ? rect.left + rect.width * 0.85
      : rect.left + rect.width * 0.6 * (i + 1) / (inputs.length + 1)
    const cy = rect.top
    r.el.style.left = (cx - d / 2) + 'px'
    r.el.style.top  = (cy - d / 2) + 'px'
  }
}

function getCenter(windowId: string, kind: 'input' | 'output', portName: string): { x: number; y: number } | null {
  const recs = portRegistry.get(windowId)
  if (!recs) return null
  const r = recs.find(r => r.kind === kind && (kind === 'output' ? true : r.portName === portName))
  if (!r) return null
  const rect = r.el.getBoundingClientRect()
  return { x: rect.left + rect.width / 2, y: rect.top + rect.height / 2 }
}

function getAllInputPorts(): { windowId: string; portName: string; el: HTMLElement; accepts?: NodeDataKind[] }[] {
  const out: { windowId: string; portName: string; el: HTMLElement; accepts?: NodeDataKind[] }[] = []
  for (const recs of portRegistry.values()) {
    for (const r of recs) {
      if (r.kind === 'input') out.push({ windowId: r.windowId, portName: r.portName, el: r.el, accepts: r.accepts })
    }
  }
  return out
}

function getOutputProduces(windowId: string): NodeDataKind | undefined {
  return portRegistry.get(windowId)?.find(r => r.kind === 'output')?.produces
}

function portSetWindowVisible(windowId: string, visible: boolean): void {
  windowVisible.set(windowId, visible)
  portRegistry.get(windowId)?.forEach(r => {
    r.el.style.visibility = (visible && r.placed) ? '' : 'hidden'
  })
}

function getOutputEl(windowId: string): HTMLElement | null {
  return portRegistry.get(windowId)?.find(r => r.kind === 'output')?.el ?? null
}

function makePortEl(kind: 'input' | 'output', windowId: string, name: string): HTMLElement {
  const el = document.createElement('div')
  el.className        = `node-port node-port-${kind}`
  el.style.visibility = 'hidden'
  el.dataset.windowId   = windowId
  el.dataset.portName = name
  el.dataset.portKind = kind
  if (name) {
    const lbl = document.createElement('span')
    lbl.className   = 'node-port-label'
    lbl.textContent = name
    el.appendChild(lbl)
  }
  return el
}

// ---------------------------------------------------------------------------
// Cables
// ---------------------------------------------------------------------------

/**
 * Each cable is drawn in its own full-screen SVG layer, so it can sit at its
 * own depth: just under the higher of its two windows, like their ports. A
 * window brought to the front brings its cables along; they never hide
 * behind it, and other windows still cover cables that belong lower down.
 */
interface CableRecord {
  id:           string
  fromWindowId: string
  toWindowId:   string
  toPortName: string
  layer:        SVGSVGElement
  path:         SVGPathElement
  label:        SVGTextElement | null   // JSON cables: the JSON's type, at the middle
}

/**
 * What a JSON cable carries, for its label: the output's declared type. A
 * mismatch is an input that expects other types; it's shown, never blocked.
 */
function jsonLabel(out: PortRecord | undefined, inp: PortRecord | undefined): { text: string; mismatch: boolean } {
  const type = out?.jsonType
  const expected = inp?.jsonTypes
  if (!expected?.length) return { text: type ?? 'json', mismatch: false }
  if (type && expected.includes(type)) return { text: type, mismatch: false }
  return { text: `${type ?? 'json'} ≠ ${expected.join(' | ')}`, mismatch: !!type }
}

/** For the cable being dragged: above every window. */
let dragLayer: SVGSVGElement
const cablePaths = new Map<string, CableRecord>()

function makeCableLayer(zIndex: string): SVGSVGElement {
  const layer = document.createElementNS('http://www.w3.org/2000/svg', 'svg')
  layer.classList.add('node-cable-layer')
  Object.assign(layer.style, {
    position: 'fixed', inset: '0', width: '100%', height: '100%',
    overflow: 'visible', zIndex,
  })
  layer.setAttribute('pointer-events', 'none')
  document.body.appendChild(layer)
  return layer
}

/** A window's depth for its cables: under the window itself, or the chip layer when docked. */
function depthOf(windowId: string): number {
  if (dockOf(windowId)) return Number(DOCKED_Z) - 1
  return (parseInt(windowEls.get(windowId)?.style.zIndex ?? '') || 800) - 1
}

let drag: {
  fromWindowId: string
  ghost:        SVGPathElement
  snap:         { windowId: string; portName: string } | null
} | null = null

function cableInit(): void {
  dragLayer = makeCableLayer('4950')   // above windows (widget.ts Z_WIN_MAX), below modals

  document.addEventListener('mousemove', onCableMove)
  document.addEventListener('mouseup',   onCableUp)
}

function addCable(cableId: string, fromWindowId: string, toWindowId: string, toPortName: string): void {
  const path = makeCablePath(false)
  const out = portRegistry.get(fromWindowId)?.find(r => r.kind === 'output')
  const inp = portRegistry.get(toWindowId)?.find(r => r.kind === 'input' && r.portName === toPortName)
  const kind = cableKind(out?.produces, inp?.accepts)
  setKind(path, kind)
  let label: SVGTextElement | null = null
  let what: string = kind
  if (kind === 'json') {
    const l = jsonLabel(out, inp)
    what = l.text
    label = document.createElementNS('http://www.w3.org/2000/svg', 'text')
    label.setAttribute('class', `node-cable-label kind-json${l.mismatch ? ' mismatch' : ''}`)
    label.textContent = l.text
    if (l.mismatch) path.classList.add('mismatch')
  }
  const title = document.createElementNS('http://www.w3.org/2000/svg', 'title')
  title.textContent = `${what} → ${toPortName} (click to disconnect)`
  path.appendChild(title)
  path.addEventListener('click', (e) => {
    e.stopPropagation()
    disconnect(cableId)
    removeCable(cableId)
    _cableChangedCb?.()
  })
  const layer = makeCableLayer('750')
  layer.appendChild(path)
  if (label) layer.appendChild(label)
  cablePaths.set(cableId, { id: cableId, fromWindowId, toWindowId, toPortName, layer, path, label })
  redrawCable(cableId)
}

function removeCable(cableId: string): void {
  cablePaths.get(cableId)?.layer.remove()
  cablePaths.delete(cableId)
}

function cableSetWindowVisible(windowId: string, visible: boolean): void {
  for (const c of cablePaths.values()) {
    if (c.fromWindowId === windowId || c.toWindowId === windowId) {
      c.layer.style.visibility = visible ? '' : 'hidden'
    }
  }
}

function redrawForWindow(windowId: string): void {
  for (const [id, c] of cablePaths) {
    if (c.fromWindowId === windowId || c.toWindowId === windowId) redrawCable(id)
  }
}

function redrawCable(cableId: string): void {
  const c = cablePaths.get(cableId)
  if (!c) return
  const from = getCenter(c.fromWindowId, 'output', '')
  const to   = getCenter(c.toWindowId,   'input',  c.toPortName)
  if (!from || !to) return
  const curve = cableCurve(from.x, from.y, to.x, to.y, !!dockOf(c.fromWindowId), !!dockOf(c.toWindowId))
  c.path.setAttribute('d', curve.d)
  if (c.label) {
    c.label.setAttribute('x', String(curve.mid.x))
    c.label.setAttribute('y', String(curve.mid.y - 8))
  }
  c.layer.style.zIndex = String(Math.max(depthOf(c.fromWindowId), depthOf(c.toWindowId)))
}

function beginDrag(fromWindowId: string): void {
  const ghost = makeCablePath(true)
  const produces = getOutputProduces(fromWindowId)
  setKind(ghost, produces ?? 'any')
  dragLayer.appendChild(ghost)
  drag = { fromWindowId, ghost, snap: null }
  // Dim the ports this output can't connect to for the duration of the drag.
  for (const inp of getAllInputPorts()) {
    if (inp.windowId !== fromWindowId && !isCompatible(produces, inp.accepts)) {
      inp.el.classList.add('node-port-incompatible')
    }
  }
}

function onCableMove(e: MouseEvent): void {
  if (!drag) return
  const from = getCenter(drag.fromWindowId, 'output', '')
  if (!from) return

  let tx = e.clientX, ty = e.clientY
  let snap: typeof drag.snap = null

  const produces = getOutputProduces(drag.fromWindowId)
  for (const inp of getAllInputPorts()) {
    if (inp.windowId === drag.fromWindowId) continue
    if (!isCompatible(produces, inp.accepts)) continue
    const c = getCenter(inp.windowId, 'input', inp.portName)
    if (!c) continue
    if (Math.hypot(e.clientX - c.x, e.clientY - c.y) < 28) {
      tx = c.x; ty = c.y
      snap = { windowId: inp.windowId, portName: inp.portName }
      inp.el.classList.add('node-port-snap')
    } else {
      inp.el.classList.remove('node-port-snap')
    }
  }

  if (!snap) getAllInputPorts().forEach(i => i.el.classList.remove('node-port-snap'))
  drag.snap = snap
  drag.ghost.setAttribute('d', bezier(from.x, from.y, tx, ty, !!dockOf(drag.fromWindowId)))
}

function onCableUp(_e: MouseEvent): void {
  if (!drag) return
  drag.ghost.remove()

  if (drag.snap) {
    const cableId = connect(drag.fromWindowId, drag.snap.windowId, drag.snap.portName)
    addCable(cableId, drag.fromWindowId, drag.snap.windowId, drag.snap.portName)
    _cableChangedCb?.()
  }

  getAllInputPorts().forEach(i => i.el.classList.remove('node-port-snap', 'node-port-incompatible'))
  drag = null
}

function makeCablePath(isDrag: boolean): SVGPathElement {
  const p = document.createElementNS('http://www.w3.org/2000/svg', 'path')
  p.setAttribute('class', isDrag ? 'node-cable node-cable-drag' : 'node-cable')
  p.setAttribute('pointer-events', isDrag ? 'none' : 'stroke')
  p.style.cursor = isDrag ? 'default' : 'pointer'
  return p
}

/**
 * A cable from (x1, y1) to (x2, y2). It leaves an output going right and
 * enters an input from the left; an end docked on a chip goes up instead.
 */
function cableCurve(x1: number, y1: number, x2: number, y2: number, fromDocked = false, toDocked = false): { d: string; mid: { x: number; y: number } } {
  const dx = Math.max(Math.abs(x2 - x1) * 0.5, 60)
  const dy = Math.max(Math.abs(y2 - y1) * 0.5, 60)
  const [c1x, c1y] = fromDocked ? [x1, y1 - dy] : [x1 + dx, y1]
  const [c2x, c2y] = toDocked   ? [x2, y2 - dy] : [x2 - dx, y2]
  return {
    d: `M ${x1} ${y1} C ${c1x} ${c1y}, ${c2x} ${c2y}, ${x2} ${y2}`,
    mid: { x: (x1 + 3 * c1x + 3 * c2x + x2) / 8, y: (y1 + 3 * c1y + 3 * c2y + y2) / 8 },   // the curve at t = 1/2
  }
}

function bezier(x1: number, y1: number, x2: number, y2: number, fromDocked = false, toDocked = false): string {
  return cableCurve(x1, y1, x2, y2, fromDocked, toDocked).d
}

// ---------------------------------------------------------------------------
// Plugin def registry
// ---------------------------------------------------------------------------

const defs = new Map<string, NodePluginDef>()

export function registerDef(pluginName: string, def: NodePluginDef): void {
  defs.set(pluginName, def)
}

export function getDef(pluginName: string): NodePluginDef | undefined {
  return defs.get(pluginName)
}

export function allDefs(): Map<string, NodePluginDef> {
  return defs
}

// ---------------------------------------------------------------------------
// Init
// ---------------------------------------------------------------------------

export function init(): void {
  cableInit()
}

// ---------------------------------------------------------------------------
// Pending — bridges the gap between preparePorts() and onWindowCreated()
// A node plugin calls preparePorts(), then immediately calls def.run() which
// internally calls ui.window(), which triggers onWindowCreated() — all sync.
// ---------------------------------------------------------------------------

interface Pending {
  def:             NodePluginDef
  pendingHandlers: { name: string; handler: InputHandler }[]
  emitter:         { fn: (d: NodeData) => void }
  windowIdRef:     { current: string | null }
}

const pending = new Map<string, Pending>()

export function preparePorts(pluginName: string, def: NodePluginDef): {
  inputs: NodeInputPort
  output: NodeOutputPort
} {
  const p: Pending = {
    def,
    pendingHandlers: [],
    emitter: { fn: () => {} },
    windowIdRef: { current: null },
  }
  pending.set(pluginName, p)

  const inputs: NodeInputPort = {
    on(portName, handler) {
      if (p.windowIdRef.current !== null) {
        registerInputHandler(p.windowIdRef.current, portName, handler)
      } else {
        p.pendingHandlers.push({ name: portName, handler })
      }
    },
  }
  const output: NodeOutputPort = {
    emit(data) { p.emitter.fn(data) },
  }
  return { inputs, output }
}

export function hasPending(pluginName: string): boolean {
  return pending.has(pluginName)
}

export function onWindowCreated(windowId: string, root: HTMLElement, pluginName: string): void {
  const p = pending.get(pluginName)
  if (!p) return
  pending.delete(pluginName)

  const { def, pendingHandlers, emitter, windowIdRef } = p
  const hasOutput = !!def.output

  registerNode(windowId, hasOutput)
  windowIdRef.current = windowId

  for (const { name, handler } of pendingHandlers) {
    registerInputHandler(windowId, name, handler)
  }

  portRegisterWindow(
    windowId,
    root,
    def.inputs ?? [],
    def.output,
    () => redrawForWindow(windowId),
  )

  if (hasOutput) {
    getOutputEl(windowId)?.addEventListener('mousedown', (e) => {
      e.stopPropagation()
      beginDrag(windowId)
    })
  }

  // JSON leaves with its declared type, unless the plugin set one itself.
  const jsonType = def.output?.type
  emitter.fn = (data) => runtimeEmit(windowId,
    jsonType && data.kind === 'json' && !data.type ? { ...data, type: jsonType } : data)
}

export function onWindowVisible(windowId: string, visible: boolean): void {
  portSetWindowVisible(windowId, visible)
  cableSetWindowVisible(windowId, visible)
}

export function onWindowClosed(windowId: string): void {
  for (const c of [...getCablesFrom(windowId), ...getCablesTo(windowId)]) {
    removeCable(c.id)
  }
  unregisterNode(windowId)
  portUnregisterWindow(windowId)
}

/** The cables currently connected. */
export function getCables(): CableEnds[] {
  return [...cables.values()].map(c => ({
    fromWindowId: c.fromWindowId,
    toWindowId:   c.toWindowId,
    toPortName:   c.toPortName,
  }));
}

/** Connect a cable (from the synced state; not reported as a user change). */
export function addCableBetween(ends: CableEnds): void {
  const cableId = connect(ends.fromWindowId, ends.toWindowId, ends.toPortName);
  addCable(cableId, ends.fromWindowId, ends.toWindowId, ends.toPortName);
}

/** Remove a cable (from the synced state; not reported as a user change). */
export function removeCableBetween(ends: CableEnds): void {
  for (const [id, c] of cables) {
    if (c.fromWindowId === ends.fromWindowId && c.toWindowId === ends.toWindowId && c.toPortName === ends.toPortName) {
      disconnect(id);
      removeCable(id);
      return;
    }
  }
}

export function isNodeWindow(windowId: string): boolean {
  return getCablesFrom(windowId).length > 0 ||
         getCablesTo(windowId).length   > 0 ||
         getOutputEl(windowId) !== null
}
