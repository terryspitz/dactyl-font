import { useState, useMemo, useEffect, useRef, useCallback } from 'react'
import {
  XY_LAYERS,
  XY_PRESETS,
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
} from './xyPad'

function clampToCtrl(val, ctrl) {
  const s = padStepFor(ctrl)
  const clamped = Math.min(ctrl.max, Math.max(ctrl.min, val))
  if (s >= 1) return Math.round(clamped)
  const str = String(s)
  const dot = str.indexOf('.')
  const decimals = dot === -1 ? 0 : str.length - dot - 1
  const rounded = Number(clamped.toFixed(decimals))
  return rounded === 0 ? 0 : rounded
}

function XyPad({
  axes,
  defaultAxes,
  controlsByCategory,
  controlDefinitions,
  dimmedAxes,
  mapping,
  lockedLayer,
  onLockedLayerChange,
  onMappingChange,
  onAxesChange,
  onClose,
}) {
  const [heldMods, setHeldMods] = useState({ shiftKey: false, ctrlKey: false })

  const ctrlByName = useMemo(() => {
    const map = new Map()
    controlDefinitions.forEach(c => map.set(c.name, c))
    return map
  }, [controlDefinitions])

  const numericByCategory = useMemo(() => {
    const groups = []
    Object.entries(controlsByCategory).forEach(([category, controls]) => {
      const rangeControls = controls.filter(c => c.type_ === 'range')
      if (rangeControls.length > 0) groups.push([category, rangeControls])
    })
    return groups
  }, [controlsByCategory])

  // Refs synced in effects so event handlers stay fresh without reading/writing
  // ref.current during render (react-hooks v7).
  const axesRef = useRef(axes)
  const workingAxesRef = useRef(axes)
  const mappingRef = useRef(mapping)
  const lockedLayerRef = useRef(lockedLayer)
  const onAxesChangeRef = useRef(onAxesChange)
  const ctrlByNameRef = useRef(ctrlByName)
  const dragRef = useRef(null)
  const pendingPatchRef = useRef(null)
  const rafRef = useRef(null)

  useEffect(() => {
    axesRef.current = axes
    if (!dragRef.current) {
      workingAxesRef.current = axes
    }
  }, [axes])

  useEffect(() => {
    mappingRef.current = mapping
  }, [mapping])

  useEffect(() => {
    lockedLayerRef.current = lockedLayer
  }, [lockedLayer])

  useEffect(() => {
    onAxesChangeRef.current = onAxesChange
  }, [onAxesChange])

  useEffect(() => {
    ctrlByNameRef.current = ctrlByName
  }, [ctrlByName])

  const flushPendingPatch = useCallback(() => {
    if (rafRef.current !== null) {
      cancelAnimationFrame(rafRef.current)
      rafRef.current = null
    }
    const patch = pendingPatchRef.current
    pendingPatchRef.current = null
    if (patch && Object.keys(patch).length > 0) {
      onAxesChangeRef.current(patch)
    }
  }, [])

  const queuePatch = useCallback((patch) => {
    pendingPatchRef.current = { ...(pendingPatchRef.current || {}), ...patch }
    if (rafRef.current === null) {
      rafRef.current = requestAnimationFrame(() => {
        rafRef.current = null
        const next = pendingPatchRef.current
        pendingPatchRef.current = null
        if (next && Object.keys(next).length > 0) {
          onAxesChangeRef.current(next)
        }
      })
    }
  }, [])

  const commitNormPair = useCallback((layerId, nx, ny, immediate = false) => {
    const pair = mappingRef.current[layerId]
    if (!pair) return
    const xCtrl = ctrlByNameRef.current.get(pair.x)
    const yCtrl = ctrlByNameRef.current.get(pair.y)
    if (!xCtrl || !yCtrl) return

    const xVal = normToAxisValue(nx, xCtrl)
    const yVal = normToAxisValue(ny, yCtrl)
    const cur = workingAxesRef.current
    const patch = {}
    if (Number(cur[pair.x]) !== xVal) patch[pair.x] = xVal
    if (Number(cur[pair.y]) !== yVal) patch[pair.y] = yVal
    if (Object.keys(patch).length === 0) return

    workingAxesRef.current = { ...cur, ...patch }
    if (immediate) {
      const combined = { ...(pendingPatchRef.current || {}), ...patch }
      pendingPatchRef.current = null
      if (rafRef.current !== null) {
        cancelAnimationFrame(rafRef.current)
        rafRef.current = null
      }
      onAxesChangeRef.current(combined)
    } else {
      queuePatch(patch)
    }
  }, [queuePatch])

  const reanchorDragIfNeeded = useCallback((nextLayer) => {
    const drag = dragRef.current
    if (!drag || nextLayer === drag.activeLayer) return
    flushPendingPatch()
    const pair = mappingRef.current[nextLayer]
    if (!pair) return
    const cur = workingAxesRef.current
    const curNx = axisValueToNorm(cur[pair.x], ctrlByNameRef.current.get(pair.x))
    const curNy = axisValueToNorm(cur[pair.y], ctrlByNameRef.current.get(pair.y))
    dragRef.current = switchDragLayer(drag, nextLayer, curNx, curNy)
  }, [flushPendingPatch])

  useEffect(() => {
    const handleKeyChange = (e) => {
      const nextMods = { shiftKey: e.shiftKey, ctrlKey: e.ctrlKey }
      setHeldMods(prev =>
        prev.shiftKey === nextMods.shiftKey && prev.ctrlKey === nextMods.ctrlKey ? prev : nextMods
      )
      reanchorDragIfNeeded(resolveActiveLayer(nextMods, lockedLayerRef.current))
    }

    const handleBlur = () => {
      setHeldMods(prev => (!prev.shiftKey && !prev.ctrlKey ? prev : { shiftKey: false, ctrlKey: false }))
      reanchorDragIfNeeded(resolveActiveLayer({ shiftKey: false, ctrlKey: false }, lockedLayerRef.current))
    }

    window.addEventListener('keydown', handleKeyChange)
    window.addEventListener('keyup', handleKeyChange)
    window.addEventListener('blur', handleBlur)
    return () => {
      window.removeEventListener('keydown', handleKeyChange)
      window.removeEventListener('keyup', handleKeyChange)
      window.removeEventListener('blur', handleBlur)
      if (rafRef.current !== null) {
        cancelAnimationFrame(rafRef.current)
        rafRef.current = null
      }
    }
  }, [reanchorDragIfNeeded])

  const activeLayer = resolveActiveLayer(heldMods, lockedLayer)
  const activeLayerMeta = XY_LAYERS.find(l => l.id === activeLayer) || XY_LAYERS[0]
  const activePair = mapping[activeLayer]
  const xCtrl = ctrlByName.get(activePair.x)
  const yCtrl = ctrlByName.get(activePair.y)
  const activeNx = axisValueToNorm(axes[activePair.x], xCtrl)
  const activeNy = axisValueToNorm(axes[activePair.y], yCtrl)
  const defaultNx = axisValueToNorm(defaultAxes[activePair.x], xCtrl)
  const defaultNy = axisValueToNorm(defaultAxes[activePair.y], yCtrl)
  const activePreset = findMatchingPreset(mapping)

  const handleResetActivePair = () => {
    onAxesChange({
      [activePair.x]: defaultAxes[activePair.x],
      [activePair.y]: defaultAxes[activePair.y],
    })
  }

  const handlePresetChange = (e) => {
    const preset = XY_PRESETS.find(p => p.name === e.target.value)
    if (!preset) return
    onMappingChange({
      base: { ...preset.mapping.base },
      shift: { ...preset.mapping.shift },
      ctrl: { ...preset.mapping.ctrl },
    })
  }

  const handlePointerDown = (e) => {
    if (e.button !== 0 && !(e.button === 2 && e.ctrlKey)) return
    e.preventDefault()
    e.currentTarget.setPointerCapture?.(e.pointerId)
    e.currentTarget.focus?.({ preventScroll: true })
    const nextMods = { shiftKey: e.shiftKey, ctrlKey: e.ctrlKey }
    setHeldMods(prev =>
      prev.shiftKey === nextMods.shiftKey && prev.ctrlKey === nextMods.ctrlKey ? prev : nextMods
    )
    const layer = resolveActiveLayer(nextMods, lockedLayerRef.current)
    const rect = e.currentTarget.getBoundingClientRect()
    workingAxesRef.current = { ...axesRef.current }
    const { drag, nx, ny } = beginPadDrag({
      pointerId: e.pointerId,
      clientX: e.clientX,
      clientY: e.clientY,
      rect,
      layer,
    })
    dragRef.current = drag
    commitNormPair(layer, nx, ny, true)
  }

  const handlePointerMove = (e) => {
    const drag = dragRef.current
    if (!drag || drag.pointerId !== e.pointerId) return
    const nextMods = { shiftKey: e.shiftKey, ctrlKey: e.ctrlKey }
    setHeldMods(prev =>
      prev.shiftKey === nextMods.shiftKey && prev.ctrlKey === nextMods.ctrlKey ? prev : nextMods
    )
    reanchorDragIfNeeded(resolveActiveLayer(nextMods, lockedLayerRef.current))
    const { drag: updated, nx, ny } = stepPadDrag(dragRef.current, e.clientX, e.clientY)
    dragRef.current = updated
    commitNormPair(updated.activeLayer, nx, ny, false)
  }

  const handlePointerEnd = (e) => {
    if (!dragRef.current || dragRef.current.pointerId !== e.pointerId) return
    flushPendingPatch()
    if (e.currentTarget.hasPointerCapture?.(e.pointerId)) {
      e.currentTarget.releasePointerCapture(e.pointerId)
    }
    dragRef.current = null
  }

  const handleSurfaceKeyDown = (e) => {
    let deltaX = 0
    let deltaY = 0
    if (e.key === 'ArrowLeft') deltaX = -1
    else if (e.key === 'ArrowRight') deltaX = 1
    else if (e.key === 'ArrowDown') deltaY = -1
    else if (e.key === 'ArrowUp') deltaY = 1
    else return

    e.preventDefault()
    const layer = resolveActiveLayer(e, lockedLayerRef.current)
    const pair = mappingRef.current[layer]
    const cx = ctrlByNameRef.current.get(pair.x)
    const cy = ctrlByNameRef.current.get(pair.y)
    if (deltaX !== 0 && cx) {
      const next = clampToCtrl(Number(axesRef.current[pair.x]) + deltaX * padStepFor(cx), cx)
      onAxesChange({ [pair.x]: next })
    } else if (deltaY !== 0 && cy) {
      const next = clampToCtrl(Number(axesRef.current[pair.y]) + deltaY * padStepFor(cy), cy)
      onAxesChange({ [pair.y]: next })
    }
  }

  const renderAxisOptions = () =>
    numericByCategory.map(([category, controls]) => (
      <optgroup key={category} label={category}>
        {controls.map(c => (
          <option key={c.name} value={c.name}>{c.name}</option>
        ))}
      </optgroup>
    ))

  return (
    <div className="xy-pad-panel" aria-label="XY Pad">
      <div className="xy-pad-header">
        <span className="xy-pad-title">XY Pad</span>
        <select
          className="xy-pad-preset"
          value={activePreset ?? '__custom__'}
          onChange={handlePresetChange}
          title="Axis mapping preset"
          aria-label="Axis mapping preset"
        >
          {!activePreset && <option value="__custom__" disabled>Custom</option>}
          {XY_PRESETS.map(p => (
            <option key={p.name} value={p.name}>{p.name}</option>
          ))}
        </select>
        <button
          type="button"
          className="xy-pad-icon-btn"
          onClick={handleResetActivePair}
          title={`Reset ${activePair.x} and ${activePair.y} to defaults`}
          aria-label={`Reset ${activePair.x} and ${activePair.y}`}
        >
          <span className="material-symbols-outlined">restart_alt</span>
        </button>
        <button
          type="button"
          className="xy-pad-icon-btn"
          onClick={onClose}
          title="Hide XY Pad"
          aria-label="Hide XY Pad"
        >
          <span className="material-symbols-outlined">close</span>
        </button>
      </div>

      <div
        className="xy-pad-surface"
        style={{ '--xy-active-color': activeLayerMeta.color }}
        tabIndex={0}
        role="application"
        aria-label={`XY Pad surface controlling ${activePair.x} and ${activePair.y} on ${activeLayerMeta.label} layer`}
        onContextMenu={e => e.preventDefault()}
        onPointerDown={handlePointerDown}
        onPointerMove={handlePointerMove}
        onPointerUp={handlePointerEnd}
        onPointerCancel={handlePointerEnd}
        onDoubleClick={handleResetActivePair}
        onKeyDown={handleSurfaceKeyDown}
      >
        <span
          className="xy-pad-origin"
          style={{ left: `${defaultNx * 100}%`, bottom: `${defaultNy * 100}%` }}
          aria-hidden="true"
        />
        <span
          className="xy-pad-crosshair-x"
          style={{ bottom: `${activeNy * 100}%` }}
          aria-hidden="true"
        />
        <span
          className="xy-pad-crosshair-y"
          style={{ left: `${activeNx * 100}%` }}
          aria-hidden="true"
        />
        {XY_LAYERS.map(layer => {
          const pair = mapping[layer.id]
          const isActive = layer.id === activeLayer
          const nx = axisValueToNorm(axes[pair.x], ctrlByName.get(pair.x))
          const ny = axisValueToNorm(axes[pair.y], ctrlByName.get(pair.y))
          return (
            <span
              key={layer.id}
              className={`xy-pad-dot${isActive ? ' active' : ''}`}
              style={{
                left: `${nx * 100}%`,
                bottom: `${ny * 100}%`,
                '--xy-dot-color': layer.color,
              }}
              aria-hidden="true"
            />
          )
        })}
        <span className={`xy-pad-readout top-left${dimmedAxes.has(activePair.y) ? ' dimmed' : ''}`}>
          ↕ {activePair.y} {formatAxisValue(axes[activePair.y], yCtrl)}
        </span>
        <span
          className="xy-pad-readout top-right xy-pad-layer-pill"
          style={{ '--xy-pill-color': activeLayerMeta.color }}
        >
          {activeLayer === 'base' ? activeLayerMeta.label : `${activeLayerMeta.badge} ${activeLayerMeta.label}`}
        </span>
        <span className={`xy-pad-readout bottom-right${dimmedAxes.has(activePair.x) ? ' dimmed' : ''}`}>
          ↔ {activePair.x} {formatAxisValue(axes[activePair.x], xCtrl)}
        </span>
      </div>

      <div className="xy-pad-rows">
        {XY_LAYERS.map(layer => {
          const pair = mapping[layer.id]
          const isActive = layer.id === activeLayer
          const isLocked = layer.id === lockedLayer
          return (
            <div
              key={layer.id}
              className={`xy-pad-row${isActive ? ' active' : ''}${isLocked ? ' locked' : ''}`}
              style={{ '--xy-row-color': layer.color }}
            >
              <button
                type="button"
                className="xy-pad-layer-btn"
                title={`${layer.title} — click to select layer`}
                aria-label={`${layer.label} layer`}
                aria-pressed={isLocked}
                onClick={() => onLockedLayerChange(layer.id)}
              >
                {layer.badge}
              </button>
              <select
                className={`xy-pad-select${dimmedAxes.has(pair.x) ? ' dimmed' : ''}`}
                value={pair.x}
                title={`X axis (${layer.label}): ${pair.x}`}
                aria-label={`${layer.label} X axis`}
                onChange={e => onMappingChange(m => setLayerAxis(m, layer.id, 'x', e.target.value))}
              >
                {renderAxisOptions()}
              </select>
              <span className="xy-pad-times" aria-hidden="true">×</span>
              <select
                className={`xy-pad-select${dimmedAxes.has(pair.y) ? ' dimmed' : ''}`}
                value={pair.y}
                title={`Y axis (${layer.label}): ${pair.y}`}
                aria-label={`${layer.label} Y axis`}
                onChange={e => onMappingChange(m => setLayerAxis(m, layer.id, 'y', e.target.value))}
              >
                {renderAxisOptions()}
              </select>
              <button
                type="button"
                className="xy-pad-swap-btn"
                title={`Swap ${layer.label} X and Y`}
                aria-label={`Swap ${layer.label} X and Y`}
                onClick={() => onMappingChange(m => swapLayerAxes(m, layer.id))}
              >
                ⇄
              </button>
            </div>
          )
        })}
      </div>
    </div>
  )
}

export default XyPad
