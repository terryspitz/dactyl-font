// Pure state, mapping, and drag-math helpers for the sidebar XY Pad.
//
// The pad maps pointer movement to 3 pairs of numeric font Axes:
// - base  (default / no modifier)
// - shift (while holding Shift)
// - ctrl  (while holding Ctrl)
//
// A fresh pointerdown moves the active layer directly to the pointer position
// (absolute mode). Switching modifier layers mid-drag transitions into
// relative mode anchored at the newly active layer's current dot, so values
// never jump when pressing or releasing Shift/Ctrl.

export const XY_LAYERS = [
  { id: 'base', label: 'Base', badge: '·', title: 'Default (no modifier)', color: '#3b82f6' },
  { id: 'shift', label: 'Shift', badge: '⇧', title: 'Hold Shift', color: '#f59e0b' },
  { id: 'ctrl', label: 'Ctrl', badge: '^', title: 'Hold Ctrl', color: '#10b981' },
]

export const XY_PRESETS = [
  {
    name: 'Typography',
    mapping: {
      base: { x: 'width', y: 'weight' },
      shift: { x: 'slant', y: 'contrast' },
      ctrl: { x: 'roundedness', y: 'serif' },
    },
  },
  {
    name: 'Calligraphy',
    mapping: {
      base: { x: 'nib', y: 'nib_angle' },
      shift: { x: 'pressure', y: 'contrast' },
      ctrl: { x: 'taper', y: 'flare' },
    },
  },
  {
    name: 'Hand-drawn',
    mapping: {
      base: { x: 'wobble', y: 'roughness' },
      shift: { x: 'ink_spread', y: 'gravity' },
      ctrl: { x: 'bounce', y: 'softness' },
    },
  },
  {
    name: 'Multi-trace',
    mapping: {
      base: { x: 'trace_spread', y: 'trace_weight' },
      shift: { x: 'traces', y: 'trace_jitter' },
      ctrl: { x: 'mobius', y: 'wobble' },
    },
  },
]

export const DEFAULT_XY_MAPPING = XY_PRESETS[0].mapping
export const XY_MAPPING_STORAGE_KEY = 'xyPadMapping'
export const XY_OPEN_STORAGE_KEY = 'xyPadOpen'

export function getNumericControls(controlDefinitions) {
  return (controlDefinitions || []).filter(c => c.type_ === 'range')
}

export function padStepFor(ctrl) {
  const span = ctrl.max - ctrl.min
  if (span <= 0) return ctrl.step || 1
  if (
    Number.isInteger(ctrl.min) &&
    Number.isInteger(ctrl.max) &&
    span >= 50 &&
    ctrl.step > 0 &&
    Math.abs(span / ctrl.step - 20) < 1e-6
  ) {
    return 1
  }
  if (ctrl.step > 0 && ctrl.step !== 0.05 && span / ctrl.step < 20) {
    return ctrl.step
  }
  return span > 5 ? 0.05 : 0.01
}

function decimalsOf(step) {
  const s = String(step)
  const dot = s.indexOf('.')
  return dot === -1 ? 0 : s.length - dot - 1
}

export function clamp01(v) {
  if (!Number.isFinite(v)) return 0
  return Math.max(0, Math.min(1, v))
}

export function axisValueToNorm(value, ctrl) {
  if (!ctrl || ctrl.max === ctrl.min) return 0
  return clamp01((Number(value) - ctrl.min) / (ctrl.max - ctrl.min))
}

export function normToAxisValue(norm, ctrl) {
  if (!ctrl || ctrl.max === ctrl.min) return ctrl ? ctrl.min : 0
  const s = padStepFor(ctrl)
  const raw = ctrl.min + clamp01(norm) * (ctrl.max - ctrl.min)
  const snapped = Math.round(raw / s) * s
  const clamped = Math.min(ctrl.max, Math.max(ctrl.min, snapped))
  const rounded = s >= 1 ? Math.round(clamped) : Number(clamped.toFixed(decimalsOf(s)))
  return rounded === 0 ? 0 : rounded
}

export function formatAxisValue(value, ctrl) {
  if (!ctrl) return String(value ?? '')
  return padStepFor(ctrl) >= 1 ? String(Math.round(Number(value))) : Number(value).toFixed(2)
}

export function resolveActiveLayer(mods, lockedLayer = 'base') {
  if (mods?.ctrlKey) return 'ctrl'
  if (mods?.shiftKey) return 'shift'
  return lockedLayer || 'base'
}

export function clientToNorm(clientX, clientY, rect) {
  const nx = rect.width > 0 ? clamp01((clientX - rect.left) / rect.width) : 0
  const ny = rect.height > 0 ? clamp01(1 - (clientY - rect.top) / rect.height) : 0
  return { nx, ny }
}

export function beginPadDrag({ pointerId, clientX, clientY, rect, layer }) {
  const { nx, ny } = clientToNorm(clientX, clientY, rect)
  const drag = {
    pointerId,
    rect,
    mode: 'absolute',
    activeLayer: layer,
    anchorClientX: clientX,
    anchorClientY: clientY,
    anchorNormX: nx,
    anchorNormY: ny,
    lastClientX: clientX,
    lastClientY: clientY,
  }
  return { drag, nx, ny }
}

export function switchDragLayer(drag, nextLayer, currentNormX, currentNormY) {
  return {
    ...drag,
    mode: 'relative',
    activeLayer: nextLayer,
    anchorClientX: drag.lastClientX,
    anchorClientY: drag.lastClientY,
    anchorNormX: clamp01(currentNormX),
    anchorNormY: clamp01(currentNormY),
  }
}

export function stepPadDrag(drag, clientX, clientY) {
  if (drag.mode === 'absolute') {
    const { nx, ny } = clientToNorm(clientX, clientY, drag.rect)
    return {
      drag: { ...drag, lastClientX: clientX, lastClientY: clientY },
      nx,
      ny,
    }
  }

  let { anchorClientX, anchorClientY, anchorNormX, anchorNormY } = drag
  const rawNx = anchorNormX + (drag.rect.width > 0 ? (clientX - anchorClientX) / drag.rect.width : 0)
  const rawNy = anchorNormY - (drag.rect.height > 0 ? (clientY - anchorClientY) / drag.rect.height : 0)

  let nx = rawNx
  if (rawNx < 0) {
    nx = 0
    anchorNormX = 0
    anchorClientX = clientX
  } else if (rawNx > 1) {
    nx = 1
    anchorNormX = 1
    anchorClientX = clientX
  }

  let ny = rawNy
  if (rawNy < 0) {
    ny = 0
    anchorNormY = 0
    anchorClientY = clientY
  } else if (rawNy > 1) {
    ny = 1
    anchorNormY = 1
    anchorClientY = clientY
  }

  return {
    drag: {
      ...drag,
      anchorClientX,
      anchorClientY,
      anchorNormX,
      anchorNormY,
      lastClientX: clientX,
      lastClientY: clientY,
    },
    nx,
    ny,
  }
}

export function setLayerAxis(mapping, layerId, slot, axisName) {
  const pair = mapping[layerId]
  const siblingSlot = slot === 'x' ? 'y' : 'x'
  const prevValue = pair[slot]
  const nextPair = { ...pair, [slot]: axisName }
  if (nextPair[siblingSlot] === axisName && prevValue !== axisName) {
    nextPair[siblingSlot] = prevValue
  }
  return { ...mapping, [layerId]: nextPair }
}

export function swapLayerAxes(mapping, layerId) {
  const pair = mapping[layerId]
  return { ...mapping, [layerId]: { x: pair.y, y: pair.x } }
}

export function findMatchingPreset(mapping) {
  const match = XY_PRESETS.find(preset =>
    XY_LAYERS.every(
      ({ id }) =>
        mapping?.[id]?.x === preset.mapping[id].x &&
        mapping?.[id]?.y === preset.mapping[id].y
    )
  )
  return match ? match.name : null
}

function cloneMapping(mapping) {
  return {
    base: { ...mapping.base },
    shift: { ...mapping.shift },
    ctrl: { ...mapping.ctrl },
  }
}

export function sanitizeXyMapping(raw, controlDefinitions) {
  const numeric = getNumericControls(controlDefinitions)
  const validNames = new Set(numeric.map(c => c.name))
  const fallbackX = numeric[0]?.name
  const fallbackY = numeric[1]?.name ?? fallbackX

  const result = cloneMapping(DEFAULT_XY_MAPPING)
  for (const { id } of XY_LAYERS) {
    const rawPair = raw?.[id]
    const defPair = DEFAULT_XY_MAPPING[id]
    const x = validNames.has(rawPair?.x)
      ? rawPair.x
      : validNames.has(defPair.x)
        ? defPair.x
        : fallbackX
    const y = validNames.has(rawPair?.y)
      ? rawPair.y
      : validNames.has(defPair.y)
        ? defPair.y
        : fallbackY
    result[id] = { x, y }
  }
  return result
}

export function loadXyMapping(controlDefinitions) {
  if (typeof localStorage === 'undefined') {
    return sanitizeXyMapping(DEFAULT_XY_MAPPING, controlDefinitions)
  }
  try {
    const stored = localStorage.getItem(XY_MAPPING_STORAGE_KEY)
    const parsed = stored ? JSON.parse(stored) : null
    return sanitizeXyMapping(parsed, controlDefinitions)
  } catch {
    return sanitizeXyMapping(DEFAULT_XY_MAPPING, controlDefinitions)
  }
}

export function saveXyMapping(mapping) {
  if (typeof localStorage === 'undefined') return
  try {
    localStorage.setItem(XY_MAPPING_STORAGE_KEY, JSON.stringify(mapping))
  } catch {
    // Ignore storage quota or private-mode errors.
  }
}

export function loadXyOpen() {
  if (typeof localStorage === 'undefined') return false
  try {
    return localStorage.getItem(XY_OPEN_STORAGE_KEY) === 'true'
  } catch {
    return false
  }
}

export function saveXyOpen(open) {
  if (typeof localStorage === 'undefined') return
  try {
    localStorage.setItem(XY_OPEN_STORAGE_KEY, open ? 'true' : 'false')
  } catch {
    // Ignore storage quota or private-mode errors.
  }
}
