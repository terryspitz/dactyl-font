import { readFileSync } from 'node:fs'
import { describe, it, expect } from 'vitest'
import {
  XY_LAYERS,
  XY_PRESETS,
  DEFAULT_XY_MAPPING,
  padStepFor,
  axisValueToNorm,
  normToAxisValue,
  formatAxisValue,
  resolveActiveLayer,
  beginPadDrag,
  switchDragLayer,
  stepPadDrag,
  setLayerAxis,
  swapLayerAxes,
  findMatchingPreset,
  sanitizeXyMapping,
  getNumericControls,
} from './xyPad'

const rangeControls = [
  { name: 'width', type_: 'range', min: 100, max: 1000, step: 45, category: 'backbone' },
  { name: 'weight', type_: 'range', min: 1, max: 200, step: 9.95, category: 'pen' },
  { name: 'contrast', type_: 'range', min: -0.5, max: 0.5, step: 0.05, category: 'pen' },
  { name: 'slant', type_: 'range', min: 0, max: 1, step: 0.05, category: 'backbone' },
  { name: 'roundedness', type_: 'range', min: 0, max: 100, step: 5, category: 'backbone' },
  { name: 'serif', type_: 'range', min: 0, max: 70, step: 3.5, category: 'ends' },
  { name: 'cursive', type_: 'range', min: 0, max: 1, step: 0.5, category: 'backbone' },
  { name: 'traces', type_: 'range', min: 1, max: 6, step: 1, category: 'traces' },
  { name: 'flatness', type_: 'range', min: 0, max: 10, step: 0.05, category: 'experimental' },
  { name: 'filled', type_: 'checkbox', min: 0, max: 1, step: 1, category: 'render' },
]

describe('padStepFor', () => {
  it('uses integer step 1 for Range axes that Api.fs divides into 20 coarse stops', () => {
    expect(padStepFor(rangeControls.find(c => c.name === 'width'))).toBe(1)
    expect(padStepFor(rangeControls.find(c => c.name === 'weight'))).toBe(1)
    expect(padStepFor(rangeControls.find(c => c.name === 'serif'))).toBe(1)
  })

  it('preserves discrete steps for SteppedFracRange axes', () => {
    expect(padStepFor(rangeControls.find(c => c.name === 'cursive'))).toBe(0.5)
    expect(padStepFor(rangeControls.find(c => c.name === 'traces'))).toBe(1)
  })

  it('uses fine fractional steps for FracRange axes', () => {
    expect(padStepFor(rangeControls.find(c => c.name === 'contrast'))).toBe(0.01)
    expect(padStepFor(rangeControls.find(c => c.name === 'slant'))).toBe(0.01)
    expect(padStepFor(rangeControls.find(c => c.name === 'flatness'))).toBe(0.05)
  })
})

describe('normalization and formatting', () => {
  const widthCtrl = rangeControls.find(c => c.name === 'width')
  const contrastCtrl = rangeControls.find(c => c.name === 'contrast')
  const cursiveCtrl = rangeControls.find(c => c.name === 'cursive')

  it('converts values to clamped [0, 1]', () => {
    expect(axisValueToNorm(100, widthCtrl)).toBe(0)
    expect(axisValueToNorm(550, widthCtrl)).toBe(0.5)
    expect(axisValueToNorm(2000, widthCtrl)).toBe(1)
    expect(axisValueToNorm(-1, widthCtrl)).toBe(0)
    expect(axisValueToNorm(0, contrastCtrl)).toBe(0.5)
    expect(axisValueToNorm(10, { min: 10, max: 10, step: 1 })).toBe(0)
  })

  it('maps normalized coordinates back with clean snapping', () => {
    expect(normToAxisValue(0.25, widthCtrl)).toBe(325)
    expect(normToAxisValue(0.5, contrastCtrl)).toBe(0)
    expect(normToAxisValue(0.8, contrastCtrl)).toBe(0.3)
    expect(normToAxisValue(0.4, cursiveCtrl)).toBe(0.5)
    expect(normToAxisValue(0.9, cursiveCtrl)).toBe(1)
  })

  it('formats integer and fractional values appropriately', () => {
    expect(formatAxisValue(340, widthCtrl)).toBe('340')
    expect(formatAxisValue(0.1, contrastCtrl)).toBe('0.10')
    expect(formatAxisValue(0.5, cursiveCtrl)).toBe('0.50')
  })
})

describe('resolveActiveLayer', () => {
  it('prefers ctrl over shift over lockedLayer', () => {
    expect(resolveActiveLayer({ shiftKey: false, ctrlKey: false }, 'base')).toBe('base')
    expect(resolveActiveLayer({ shiftKey: false, ctrlKey: false }, 'shift')).toBe('shift')
    expect(resolveActiveLayer({ shiftKey: true, ctrlKey: false }, 'base')).toBe('shift')
    expect(resolveActiveLayer({ shiftKey: false, ctrlKey: true }, 'base')).toBe('ctrl')
    expect(resolveActiveLayer({ shiftKey: true, ctrlKey: true }, 'base')).toBe('ctrl')
  })
})

describe('drag math and relative mid-drag layer switching', () => {
  const rect = { left: 10, top: 20, width: 200, height: 100 }

  it('starts in absolute mode with bottom-left origin', () => {
    const { drag, nx, ny } = beginPadDrag({
      pointerId: 1,
      clientX: 110,
      clientY: 45,
      rect,
      layer: 'base',
    })
    expect(drag.mode).toBe('absolute')
    expect(nx).toBeCloseTo(0.5)
    expect(ny).toBeCloseTo(0.75)
  })

  it('switches base -> shift -> base -> ctrl in relative mode without jumping', () => {
    let { drag } = beginPadDrag({
      pointerId: 1,
      clientX: 110,
      clientY: 70,
      rect,
      layer: 'base',
    })
    // Move base slightly
    let step = stepPadDrag(drag, 130, 60)
    drag = step.drag
    expect(step.nx).toBeCloseTo(0.6)
    expect(step.ny).toBeCloseTo(0.6)

    // Hold Shift mid-drag: Shift dot is at (0.2, 0.8), must stay there until pointer moves
    drag = switchDragLayer(drag, 'shift', 0.2, 0.8)
    expect(drag.mode).toBe('relative')
    step = stepPadDrag(drag, 130, 60)
    drag = step.drag
    expect(step.nx).toBeCloseTo(0.2)
    expect(step.ny).toBeCloseTo(0.8)

    // Move +20px right, +10px down -> dx=+0.1, dy=-0.1
    step = stepPadDrag(drag, 150, 70)
    drag = step.drag
    expect(step.nx).toBeCloseTo(0.3)
    expect(step.ny).toBeCloseTo(0.7)

    // Release Shift back to base at (0.6, 0.6) -> no jump
    drag = switchDragLayer(drag, 'base', 0.6, 0.6)
    step = stepPadDrag(drag, 150, 70)
    drag = step.drag
    expect(step.nx).toBeCloseTo(0.6)
    expect(step.ny).toBeCloseTo(0.6)

    // Hold Ctrl at (0.9, 0.1) -> no jump, then nudge left/up
    drag = switchDragLayer(drag, 'ctrl', 0.9, 0.1)
    step = stepPadDrag(drag, 130, 50)
    drag = step.drag
    expect(step.nx).toBeCloseTo(0.8)
    expect(step.ny).toBeCloseTo(0.3)
  })

  it('re-anchors when clamped at an edge so reversing has no dead zone', () => {
    const start = beginPadDrag({ pointerId: 1, clientX: 100, clientY: 70, rect, layer: 'base' })
    let drag = switchDragLayer(start.drag, 'shift', 0.9, 0.5)

    // Drag far past the right edge (clientX 250 -> rawNx = 0.9 + 150/200 = 1.65)
    let step = stepPadDrag(drag, 250, 70)
    drag = step.drag
    expect(step.nx).toBe(1)

    // Immediately reverse left by 20px (0.1 width) -> should drop to 0.9 right away
    step = stepPadDrag(drag, 230, 70)
    expect(step.nx).toBeCloseTo(0.9)
  })
})

describe('mapping helpers and preset validity', () => {
  it('auto-swaps the sibling slot when selecting the same axis twice in a layer', () => {
    const next = setLayerAxis(DEFAULT_XY_MAPPING, 'base', 'x', 'weight')
    expect(next.base).toEqual({ x: 'weight', y: 'width' })
    expect(next.shift).toEqual(DEFAULT_XY_MAPPING.shift)
  })

  it('swaps X and Y for a layer', () => {
    const next = swapLayerAxes(DEFAULT_XY_MAPPING, 'shift')
    expect(next.shift).toEqual({ x: 'contrast', y: 'slant' })
  })

  it('identifies matching presets and returns null for custom mappings', () => {
    expect(findMatchingPreset(DEFAULT_XY_MAPPING)).toBe('Typography')
    expect(findMatchingPreset(XY_PRESETS[2].mapping)).toBe('Hand-drawn')
    expect(findMatchingPreset(swapLayerAxes(DEFAULT_XY_MAPPING, 'base'))).toBeNull()
  })

  it('sanitizes invalid, missing, and checkbox axis names back to valid defaults', () => {
    const sanitized = sanitizeXyMapping(
      {
        base: { x: 'filled', y: 'nonexistent' },
        shift: { x: 'cursive', y: 'width' },
      },
      rangeControls
    )
    expect(sanitized.base).toEqual({ x: 'width', y: 'weight' })
    expect(sanitized.shift).toEqual({ x: 'cursive', y: 'width' })
    expect(sanitized.ctrl).toEqual({ x: 'roundedness', y: 'serif' })
  })

  it('filters to numeric controls only', () => {
    expect(getNumericControls(rangeControls).some(c => c.name === 'filled')).toBe(false)
  })

  it('uses only valid range axis names defined in src/generator/Axes.fs for all presets', () => {
    const axesFs = readFileSync(new URL('../../src/generator/Axes.fs', import.meta.url), 'utf8')
    const validRangeAxes = new Set()
    const controlLineRe = /^\s*\[?\s*"([a-z0-9_]+)",\s*(Range|FracRange|SteppedFracRange)\(/gm
    let match
    while ((match = controlLineRe.exec(axesFs)) !== null) {
      validRangeAxes.add(match[1])
    }
    expect(validRangeAxes.size).toBeGreaterThan(20)

    for (const preset of XY_PRESETS) {
      for (const { id } of XY_LAYERS) {
        const pair = preset.mapping[id]
        expect(validRangeAxes.has(pair.x), `${preset.name}.${id}.x = ${pair.x}`).toBe(true)
        expect(validRangeAxes.has(pair.y), `${preset.name}.${id}.y = ${pair.y}`).toBe(true)
        expect(pair.x).not.toBe(pair.y)
      }
    }
  })
})
