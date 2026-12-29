const data=exampleCells()
const branchColors={'Root':'#7850cc','Branch A':'#008d90','Branch B':'#407bed','Branch C':'#f2843c','Branch D':'#d4549f'}
let categorical=false, observer, points=[]
function paint(){
 const cv=$('canvas')
 if(!cv)return
 const w=cv.clientWidth,h=cv.clientHeight,scale=Math.max(2,devicePixelRatio)
 cv.width=w*scale;cv.height=h*scale
 const c=cv.getContext('2d')
 c.scale(scale,scale)
 const css=getComputedStyle(document.body),val=k=>css.getPropertyValue('--'+k)
 c.fillStyle=val('bg');c.fillRect(0,0,w,h)
 const mini=w<540,left=mini?25:54,right=w-(mini?10:126),top=mini?16:15,bottom=h-(mini?75:51)
 const X=x=>left+(x+11)/22*(right-left),Y=y=>top+(7-y)/14*(bottom-top)
 function line(x,y,a,b){c.beginPath();c.moveTo(x,y);c.lineTo(a,b);c.stroke()}
 function label(s,x,y,align='center',bold=false){
   c.font=(bold?'600 ':'')+(mini?12:14)+'px Arial,sans-serif'
   c.textAlign=align;c.textBaseline='middle';c.fillStyle=val(bold?'ink':'sub');c.fillText(s,x,y)
 }
 c.strokeStyle=val('axis');c.lineWidth=.85
 line(left,top,left,bottom);line(left,bottom,right,bottom)
 if(!mini){
  for(const x of [-10,-5,0,5,10]){line(X(x),bottom,X(x),bottom+5);label(x,X(x),bottom+17)}
  for(const y of [-5,0,5]){line(left-5,Y(y),left,Y(y));label(y,left-11,Y(y),'right')}
 }
 label('Component 1',(left+right)/2,bottom+(mini?15:40))
 c.save();c.translate(12,(top+bottom)/2);c.rotate(-Math.PI/2);label('Component 2',0,0);c.restore()
 const gradient=['#440154','#482475','#433e85','#365d96','#277f9c','#16998f','#1ab181','#53c965','#9ad93c','#d6e32c','#f5db26']
 if(document.documentElement.classList.contains('dark'))gradient.splice(0,4,'#9964e8','#895add','#776ada','#5478cb')
 function ramp(g){gradient.forEach((col,i)=>g.addColorStop(i/(gradient.length-1),col))}
 const off=document.createElement('canvas').getContext('2d');off.canvas.width=256
 const grad=off.createLinearGradient(0,0,256,0);ramp(grad);off.fillStyle=grad;off.fillRect(0,0,256,1)
 const rgb=off.getImageData(0,0,256,1).data
 const colors=Array.from({length:256},(_,i)=>'rgb('+rgb.slice(4*i,4*i+3).join(',')+')')
 function dot(x,y,r,col){c.fillStyle=col;c.beginPath();c.arc(x,y,r,0,Math.PI*2);c.fill()}
 c.globalAlpha=.79
 points=data.map(d=>{
   const x=X(d.x),y=Y(d.y)
   dot(x,y,Math.min(2.65,Math.max(1.04,(right-left)/340)),categorical?branchColors[d.group]:colors[Math.round(d.time*255)])
   return {x,y,d}
 })
 c.globalAlpha=1
 const a=right+27, mid=(top+bottom)/2
 if(categorical){
   if(!mini)label('Branch',a,mid-80,'left',true)
   Object.entries(branchColors).forEach(([name,col],j)=>{
     const x=mini? w/2-121+86*(j%3):a+5,y=mini?h-34+22*Math.floor(j/3):mid-48+j*29
     dot(x,y,5,col);label(name,x+12,y,'left')
   })
 }else if(mini){
   const g=c.createLinearGradient(102,0,w-24,0);ramp(g);c.fillStyle=g;c.fillRect(102,h-30,w-126,10)
   label('Pseudotime',10,h-25,'left',true)
   for(let j=0;j<=4;j++)label(j/4,102+(w-126)*j/4,h-9)
 }else{
   label('Pseudotime',a,mid-96,'left',true)
   const g=c.createLinearGradient(0,mid+85,0,mid-71);ramp(g);c.fillStyle=g;c.fillRect(a+2,mid-71,16,156)
   for(let j=0;j<=4;j++)label((j/4).toFixed(2),a+29,mid+85-j*39,'left')
 }
}
function initPlot(){
 const cv=$('canvas'),box=$('.plot'),big=$('#large'),tip=$('#tip')
 categorical=false
 observer=new ResizeObserver(paint);observer.observe(cv)
 all('.switch button').forEach((b,i)=>b.onclick=()=>{
  categorical=!!i;all('.switch button').forEach(x=>x.setAttribute('aria-pressed',x===b));paint()
 })
 cv.onpointermove=cv.onclick=e=>{
  const r=cv.getBoundingClientRect(),x=e.clientX-r.left,y=e.clientY-r.top
  let dist=110,found
  for(const p of points){const d=(p.x-x)**2+(p.y-y)**2;if(d<dist){dist=d;found=p}}
  tip.hidden=!found
  if(found){
   const d=found.d
   tip.textContent=d.id+' · '+d.group+' · '+d.time.toFixed(3)
   tip.style.left=Math.min(r.width-98,Math.max(98,found.x))+'px'
   tip.style.top=(found.y<43?found.y+58:found.y)+'px'
  }
 }
 cv.onpointerleave=()=>tip.hidden=true
 $('#save').onclick=()=>{
  const a=document.createElement('a');a.href=cv.toDataURL();a.download='tTraj-'+(categorical?'branch':'pseudotime')+'.png';a.click()
 }
 function setExpand(open){
  const b=$('#expand');b.innerHTML=icon(open?'close':'expand');b.title=open?'Close expanded plot':'Expand plot';b.setAttribute('aria-label',b.title)
 }
 $('#expand').onclick=()=>{
  if(big.open){big.close();return}
  big.append(box);setExpand(true);big.showModal();paint()
 }
 big.onclose=()=>{if($('figure')){$('figure').prepend(box);setExpand(false);paint();$('#expand').focus()}else big.replaceChildren()}
}
