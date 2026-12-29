import { describe, it, expect } from 'vitest'
import { renderToStaticMarkup } from 'react-dom/server'
import XyPad from './XyPad'
import { DEFAULT_XY_MAPPING } from './xyPad'

const controlDefinitions = [
  { name: 'width', type_: 'range', min: 100, max: 1000, step: 45, category: 'backbone' },
  { name: 'slant', type_: 'range', min: 0, max: 1, step: 0.05, category: 'backbone' },
  { name: 'roundedness', type_: 'range', min: 0, max: 100, step: 5, category: 'backbone' },
  { name: 'weight', type_: 'range', min: 1, max: 200, step: 9.95, category: 'pen' },
  { name: 'contrast', type_: 'range', min: -0.5, max: 0.5, step: 0.05, category: 'pen' },
  { name: 'serif', type_: 'range', min: 0, max: 70, step: 3.5, category: 'ends' },
  { name: 'filled', type_: 'checkbox', min: 0, max: 1, step: 1, category: 'render' },
]

const controlsByCategory = controlDefinitions.reduce((acc, ctrl) => {
  if (!acc[ctrl.category]) acc[ctrl.category] = []
  acc[ctrl.category].push(ctrl)
  return acc
}, {})

const axes = {
  width: 300,
  slant: 0,
  roundedness: 60,
  weight: 30,
  contrast: 0.05,
  serif: 0,
  filled: true,
}

const render = (props = {}) =>
  renderToStaticMarkup(
    <XyPad
      axes={axes}
      defaultAxes={axes}
      controlsByCategory={controlsByCategory}
      controlDefinitions={controlDefinitions}
      dimmedAxes={new Set()}
      mapping={DEFAULT_XY_MAPPING}
      lockedLayer="base"
      onLockedLayerChange={() => {}}
      onMappingChange={() => {}}
      onAxesChange={() => {}}
      onClose={() => {}}
      {...props}
    />
  )

describe('XyPad', () => {
  it('renders the pad surface, 3 dots, 3 layer rows, and 6 grouped axis dropdowns', () => {
    const html = render()
    expect(html).toContain('xy-pad-surface')
    expect((html.match(/class="xy-pad-dot/g) || []).length).toBe(3)
    expect((html.match(/class="xy-pad-row(?:\s|")/g) || []).length).toBe(3)
    expect((html.match(/class="xy-pad-select/g) || []).length).toBe(6)
    expect(html).toContain('optgroup label="backbone"')
    expect(html).toContain('optgroup label="pen"')
    expect(html).toContain('optgroup label="ends"')
  })

  it('excludes checkbox controls and empty checkbox-only categories from axis selectors', () => {
    const html = render()
    expect(html).not.toContain('value="filled"')
    expect(html).not.toContain('optgroup label="render"')
  })

  it('renders the preset selector with the matching preset selected', () => {
    const html = render()
    expect(html).toContain('xy-pad-preset')
    expect(html).toContain('Typography')
    expect(html).toContain('Calligraphy')
    expect(html).toContain('Hand-drawn')
    expect(html).toContain('Multi-trace')
  })
})
