const $=s=>document.querySelector(s), all=s=>[...document.querySelectorAll(s)]
const icons={
 down:'M5 9l7 7 7-7',search:'M18 10a8 8 0 1 1-16 0 8 8 0 1 1 16 0M16 16l6 6',
 moon:'M20.8 14A9 9 0 0 1 10 3.2 9 9 0 1 0 20.8 14Z',
 sun:'M17 12a5 5 0 1 0-10 0 5 5 0 1 0 10 0M12 1v2m0 18v2M1 12h2m18 0h2M4 4l1.5 1.5m13 13L20 20M4 20l1.5-1.5m13-13L20 4',
 menu:'M3 5h18M3 12h18M3 19h18',person:'M16 7a4 4 0 1 1-8 0 4 4 0 1 1 8 0M4 21v-2a6 5 0 0 1 6-5h4a6 5 0 0 1 6 5v2',
 calendar:'M5 5h14q2 0 2 2v12q0 2-2 2H5q-2 0-2-2V7q0-2 2-2ZM7 3v4m10-4v4M3 10h18',
 download:'M12 3v12m-5-5 5 5 5-5M4 15v4q0 2 2 2h12q2 0 2-2v-4',
 code:'M7 6l-6 6 6 6m10-12 6 6-6 6M14 4l-4 16',copy:'M9 8h10q2 0 2 2v9q0 2-2 2H9q-2 0-2-2v-9q0-2 2-2ZM3 15V5q0-2 2-2h10',
 expand:'M4 9V4h5m6 0h5v5M4 15v5h5m6 0h5v-5', close:'M5 5l14 14M19 5 5 19',
 link:'M10 13a4 4 0 0 0 6 0l4-4a4.25 4.25 0 0 0-6-6l-2 2M14 11a4 4 0 0 0-6 0l-4 4a4.25 4.25 0 0 0 6 6l2-2'
}
const icon=name=>'<i aria-hidden="true"><svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.85" stroke-linecap="round" stroke-linejoin="round"><path d="'+icons[name]+'"/></svg></i>'
all('[data-icon]').forEach(el=>el.outerHTML=icon(el.dataset.icon))
const btn=(id,label,svg)=>`<button class="icon" id="${id}" title="${label}" aria-label="${label}">${icon(svg)}</button>`
const plot=`<figure><div class="plot"><div class="tools"><div class="switch" role="group" aria-label="Color cells by"><button aria-pressed="true">Pseudotime</button><button aria-pressed="false">Branch</button></div>
${btn("save","Download plot as PNG","download")}${btn("expand","Expand plot","expand")}</div>
<div class="chart"><canvas role="img" aria-label="Simulated single-cell embedding with four branches extending from a shared root."></canvas><div id="tip" hidden></div></div></div>
<figcaption>Simulated single-cell trajectories. Each point represents one cell. Select <strong>Branch</strong> to see which cells share a path.</figcaption></figure>`
const escapeText=s=>s.replaceAll('&','&amp;').replaceAll('<','&lt;').replaceAll('>','&gt;')
const block=s=>`<div class="block"><pre>${escapeText(s).replace(/"[^"]*"|\b[\w.]+(?=\()/g,x=>x.startsWith('"')?'<small>'+x+'</small>':'<b>'+x+'</b>')}</pre><button class="icon copy" title="Copy code" aria-label="Copy code">${icon('copy')}</button></div>`

const pages={}
for(const page of all('#article-source .chapter')){
  const sections=[...page.querySelectorAll('.topic')].map(el=>{
    el.querySelectorAll('.plot-slot').forEach(slot=>slot.outerHTML=plot)
    el.querySelectorAll('pre').forEach(pre=>{
      const parent=pre.parentElement
      const html=block(pre.textContent.trimEnd())
      if(parent.classList.contains('sourceCode'))parent.outerHTML=html
      else pre.outerHTML=html
    })
    return [el.dataset.anchor,el.dataset.title,el.innerHTML]
  })
  pages[page.dataset.page]={title:page.dataset.title,sections}
}
$('#article-source').remove()
