const el = id => document.getElementById(id)
const put = (id, value) => el(id).textContent = value
const answer = i => state.answers[state.rows[i].id]
const pending = i => !answer(i) || answer(i).value === '?'
const text = value => value === 1 ? 'Yes' : 'No'
let state, index = 0, busy = false, dirty = false

async function request(batch, action, fields = {}) {
  if (busy) return
  busy = true
  document.querySelector('main').inert = true
  put('status', action === 'compare' ? 'Checking saved decisions on CT 106…' : 'Working…')
  try {
    const response = await fetch('/api', {
      method: 'POST', headers: {'X-Review':'1','Content-Type':'application/json'},
      body: JSON.stringify({batch, action, revision:state?.revision, ...fields})
    })
    const data = await response.json()
    if (!response.ok) throw Error(data.error)
    state = data
    dirty = false
    localStorage.setItem('cp13-batch', batch)
    if (!action) {
      index = Math.max(0, state.rows.findIndex((_, i) => pending(i)))
    } else if (action === 'save') {
      const order = state.rows.map((_, i) => (index+i+1) % state.rows.length)
      index = order.find(i => !answer(i)) ?? order.find(pending) ?? index
    }
    render()
    put('status', state.locked ? 'Decisions locked' : action === 'save' ? 'Saved to DataLake' : '')
  } catch (error) {
    put('status', error.message)
    if (state) el('batch').value = state.batch
  } finally {
    busy = false
    document.querySelector('main').inert = false
  }
}

function identify(line, part) {
  const time = document.createElement('time')
  time.textContent = part.timecode
  const speaker = document.createElement('b')
  const stream = part.source === 'subtitle'
  speaker.textContent = stream ? (state.rows[index].streamer || 'Stream') + ' · subtitles' : part.speaker || 'Unknown chatter'
  const hue = Array.from(speaker.textContent).reduce((h,c) => (h*31+c.codePointAt(0))%360,0)
  speaker.style.color = stream ? '#865820' : 'hsl('+hue+',55%,30%)'
  line.append(time,speaker)
}

function renderConversation() {
  const row = state.rows[index]
  const context = el('context')
  const prior = row.context.slice(-Number(el('window').value))
  context.replaceChildren()
  put('shown',prior.length+' shown · oldest first')
  for (const part of prior) {
    const line = document.createElement('div')
    if (part.source === 'subtitle') line.className = 'stream'
    else if (part.speaker && part.speaker === row.speaker) line.className = 'same'
    identify(line,part)
    line.append(part.text)
    context.append(line)
  }
  if (!prior.length) put('context','Start of stream')
  context.scrollTop = context.scrollHeight
  el('speaker').replaceChildren()
  identify(el('speaker'),row)
  put('text',row.text)
}

el('window').value = localStorage.getItem('cp13-window') || '8'
el('window').onchange = () => {
  localStorage.setItem('cp13-window',el('window').value)
  renderConversation()
}

function render() {
  const {rows, locked, results, batch, rubric, total} = state
  put('mode', 'CP13 · ' + state.reviewer + (locked ? ' · Locked' : ' · Blind coding'))
  if (!el('batch').length) {
    for (let n=1; n<=total; n++) el('batch').add(new Option('Batch '+n, n))
  }
  el('batch').value = batch
  el('nextBatch').disabled = batch === total
  put('name', rubric.name)
  put('definition', rubric.definition)
  put('position', (index+1)+' of '+rows.length)
  el('prev').disabled = index === 0
  el('next').disabled = index === rows.length-1
  renderConversation()
  el('note').value = answer(index)?.note ?? ''
  el('note').disabled = locked
  for (const button of document.querySelectorAll('[data-v]')) {
    button.disabled = locked
    button.classList.toggle('chosen',button.dataset.v === answer(index)?.value)
  }
  const decided = rows.filter((_,i) => !pending(i)).length
  const unsure = rows.filter((_,i) => answer(i)?.value === '?').length
  put('count', decided+' decided · '+unsure+' unsure')
  el('progress').max = rows.length
  el('progress').value = decided
  el('grid').replaceChildren()
  rows.forEach((_, i) => {
    const b = document.createElement('button')
    b.textContent = i+1
    b.className = !answer(i) ? '' : pending(i) ? 'unsure' : 'done'
    if (index === i) b.classList.add('current')
    b.onclick = () => go(i)
    el('grid').append(b)
  })
  el('resolve').hidden = !unsure
  el('lock').hidden = locked || decided !== rows.length
  el('compare').hidden = !locked || !!results
  el('hint').hidden = locked
  el('results').hidden = !results
  el('summary').replaceChildren()
  if (results) showResults(results)
}

function showResults(r) {
  put('results', 'You · '+text(+answer(index).value)+'    Model · '+text(r.model[index])+
      '    Archive · '+text(r.archive[index]))
  const summary = el('summary')
  summary.replaceChildren()
  for (const [name, m] of [['Model',r.machine],['Archive',r.original]]) {
    const p = document.createElement('p')
    p.textContent = name+' vs you · '+(m.tp+m.tn)+'/'+m.n+' agree · κ '+(m.kappa?.toFixed(3) ?? 'undefined')+
      ' · '+m.fp+' extra positives · '+m.fn+' missed'
    summary.append(p)
  }
  summary.append(r.run+' · Exploratory sample')
}

function leave() {
  if (busy || (dirty && !confirm('Discard the unsaved note?'))) return false
  dirty = false
  return true
}
function go(i) {
  if (leave()) {index = i; render(); put('status','')}
}
function decide(value) {
  if (state && !state.locked && !busy) request(state.batch,'save',{
    id:state.rows[index].id, value, window:Number(el('window').value), note:el('note').value
  })
}
el('note').oninput = () => {dirty=true; put('status','Save your note by choosing a decision.')}
window.onbeforeunload = e => {if (dirty || busy) e.preventDefault()}
el('batch').onchange = e => {
  if (leave()) request(+e.target.value)
  else e.target.value = state.batch
}
el('nextBatch').onclick = () => {if (leave()) request(state.batch+1)}
el('prev').onclick = () => go(index-1)
el('next').onclick = () => go(index+1)
el('resolve').onclick = () => go(state.rows.findIndex((_,i)=>answer(i)?.value === '?'))
el('lock').onclick = () => {
  if (leave() && confirm('Permanently lock these decisions before seeing the comparison?')) request(state.batch,'lock')
}
el('compare').onclick = () => request(state.batch,'compare')
document.querySelectorAll('[data-v]').forEach(b => b.onclick = () => decide(b.dataset.v))
document.onkeydown = e => {
  if (e.repeat || e.ctrlKey || e.metaKey || e.altKey || e.target.matches('textarea,select')) return
  if (['0','1','?'].includes(e.key)) decide(e.key)
}
request(Number(localStorage.getItem('cp13-batch')) || 1)
