const choices=$('#choices'),nav=$('nav'),search=$('#searchbox'),input=$('input'),hits=$('#hits')
let key, timer
const entries=Object.entries(pages)
function menus(open=false,dropdown=false){
 nav.classList.toggle('open',open);$('#toggle').setAttribute('aria-expanded',open)
 choices.hidden=!dropdown;$('#articles').setAttribute('aria-expanded',dropdown)
}
$('#articles').onclick=()=>menus(true,choices.hidden)
$('#toggle').onclick=()=>menus(!nav.classList.contains('open'))
document.addEventListener('click',e=>{
 if(!e.target.closest('nav,#toggle')||e.target.closest('a'))menus()
 if(e.target===search||e.target===$('#large'))e.target.close()
})
function highlight(){
 const sections=all('section'),active=sections.filter(s=>s.getBoundingClientRect().top<=140).pop()||sections[0]
 const end=innerHeight+scrollY>=document.documentElement.scrollHeight-3&&scrollY>0
 all('#toc a').forEach((a,i)=>a.classList.toggle('active',end?i===sections.length-1:sections[i]===active))
}
function render(){
 const id=location.hash.slice(1)
 const [name,page]=entries.find(([k,p])=>id==='main'?k===key:p.sections.some(s=>s[0]===id))||entries[0]
 if(name!==key){
   key=name;observer?.disconnect()
   document.title=page.title+(name==='article'?'':' · tTraj')
   $('main').innerHTML='<h1>'+page.title+'</h1><div class="by"><span>'+icon('person')+'Luis Alvarez</span><span>'+icon('calendar')+'December 28, 2026</span></div>'+
   page.sections.map(([hash,title,html])=>`<section id="${hash}"><h2>${title}<a href="#${hash}" aria-label="Link to ${title}">${icon('link')}</a></h2>${html}</section>`).join('')
   $('#toc').innerHTML=page.sections.map(([hash,title])=>`<a href="#${hash}">${title}</a>`).join('')
   $('#resources').innerHTML='<a download href="tTraj-example.R">'+icon('download')+'Download R script</a><a download href="tTraj-cells.csv">'+icon('download')+'Download data</a><a href="index.Rmd.txt">'+icon('code')+'View source</a>'
   all('nav > a,#articles').forEach((a,i)=>a.classList.toggle('current',i===(name==='start'?0:name==='reference'?1:2)))
   all('.copy').forEach(b=>b.onclick=async()=>{
    const pre=b.previousElementSibling
    try{await navigator.clipboard.writeText(pre.textContent);notify('Copied code')}
    catch{const r=document.createRange();r.selectNodeContents(pre);getSelection().removeAllRanges();getSelection().addRange(r);notify('Code selected. Use Ctrl+C or ⌘C to copy.')}
   })
   if(name==='article')initPlot()
 }
 if(!id||id===page.sections[0][0]||id==='main')window.scrollTo(0,0)
 else document.getElementById(id)?.scrollIntoView()
 highlight()
}
function notify(s){clearTimeout(timer);$('#notice').textContent=s;timer=setTimeout(()=>$('#notice').textContent='',2600)}
function displayTheme(dark){
 document.documentElement.classList.toggle('dark',dark)
 $('#theme').innerHTML=icon(dark?'sun':'moon')
 $('#theme').setAttribute('aria-label','Switch to '+(dark?'light':'dark')+' mode');paint()
}
$('#theme').onclick=()=>{
 const d=!document.documentElement.classList.contains('dark');displayTheme(d)
 try{localStorage.setItem('ttraj-theme',d?'dark':'light')}catch{}
}
try{displayTheme(localStorage.getItem('ttraj-theme')==='dark')}catch{}
function results(){
 const q=input.value.trim().toLowerCase()
 hits.innerHTML=entries.flatMap(([,p])=>p.sections.filter(([h,t,s],i)=>q?(t+' '+s.replace(/<[^>]*>/g,'')+' '+p.title).toLowerCase().includes(q):i===0)
 .map(([h,t])=>`<a href="#${h}">${q?t:p.title}<small>${q?p.title:t}</small></a>`)).join('')||'<p>No matching sections. Try “pseudotime” or “cell”.</p>'
}
input.oninput=results
$('#find').onclick=()=>{input.value='';results();search.showModal();input.focus()}
hits.onclick=e=>{if(e.target.closest('a'))search.close()}
document.addEventListener('keydown',e=>{
 if(e.key==='Escape')menus()
 if(search.open){
  if(e.key==='Enter'&&e.target===input){e.preventDefault();$('#hits a')?.click()}
  if(['ArrowUp','ArrowDown'].includes(e.key)){
   e.preventDefault();const list=[input,...all('#hits a')],i=list.indexOf(document.activeElement)
   list[(i+(e.key==='ArrowUp'?-1:1)+list.length)%list.length].focus()
  }
 }else if(!$('#large').open&&(e.key==='/'||((e.metaKey||e.ctrlKey)&&e.key==='k'))){e.preventDefault();$('#find').click()}
})
window.addEventListener('hashchange',render)
window.addEventListener('scroll',highlight,{passive:true})
document.addEventListener('click',e=>{
 const a=e.target.closest('a[href^="#"]')
 if(a?.hash==='#main'){e.preventDefault();window.scrollTo(0,0);$('main').focus({preventScroll:true});return}
 if(a&&a.hash===location.hash){e.preventDefault();render()}
})
render()
