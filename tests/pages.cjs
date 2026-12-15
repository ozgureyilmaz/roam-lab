const {chromium}=require('playwright')
;(async()=>{
const b=await chromium.launch({channel:"chrome",headless:true})
let p=await b.newPage({viewport:{width:1370,height:860}}),t=Date.now()
p.on("console",m=>console.log(m.type(),m.text().slice(0,230)))
p.on("requestfailed",r=>console.log("FAILED",r.url().slice(0,140)))
p.on("response",r=>{if(r.status()>=400||r.url().includes('.wasm'))console.log(r.status(),r.url().slice(0,120))})
try {
let res=await p.goto("https://ozgureyilmaz.github.io/roam-lab/",{waitUntil:"domcontentloaded",timeout:60000})
console.log("status",res.status())
if(!res.ok())throw Error('Site unavailable')
let app
for(let i=0;i<110;i++){
 await p.waitForTimeout(2000)
 for(let f of p.frames())if(await f.locator("#cartBadge span").count())app=f
 if(app)break
 if(i%10===0)console.log('elapsed',i*2,p.frames().length)
}
if(!app)throw Error("App not ready")
console.log("Ready",(Date.now()-t)/1000)
const click=s=>app.locator(s).first().click({timeout:30000})
const show=t=>app.getByText(t,{exact:true}).first().waitFor({timeout:30000})
const tab=name=>click('a[data-value="'+name+'"]')
await click('#browse');await click('#catalog tr:has-text("Sora")');await click('#add');await show('490 TL')
console.log("cart OK")
await tab('shop')
const row=app.locator('#catalog tbody tr:has-text("Sora")')
await row.waitFor()
if (!await row.evaluate(e=>e.classList.contains("selected"))) await row.click()
await app.locator('#detail strong').getByText('Sora').waitFor()
await click('input[name="stars"][value="1"]');await click('#rate');await row.locator('td:last-child').getByText('2',{exact:true}).waitFor()
await tab('analysis');await show('11 votes');await app.waitForSelector('#prices img');console.log("rating OK")
await tab('market');await app.waitForSelector('#unitPrice img');await app.selectOption('#area','Japan')
await app.getByText(/37 of 69/).first().waitFor({timeout:30000});console.log('filter OK')
await p.waitForTimeout(1500);await p.screenshot({path:'live-market.png'})
for(let [label,id] of [['prices','frequency'],['coverage','heat'],['sources','evidence']]){
 await click('#marketTab [data-value="'+label+'"]')
 await app.waitForSelector('#'+id+(id==='evidence'?' a':' img'),{timeout:30000});console.log(label,'OK')
}
await tab('contact');await app.waitForSelector('.leaflet-marker-icon',{timeout:30000});console.log("map OK")
await tab('lab');await show('Hikari · 790 TL');await click('#complete');await show('Kumo · 590 TL');console.log('agent OK')
const [d]=await Promise.all([p.waitForEvent('download',{timeout:30000}),click('#export')])
const data=JSON.parse(require('fs').readFileSync(await d.path(),'utf8'))
if(d.suggestedFilename()!=='complete.json'||data.length!==10||data[1].hotspot_gb!==10)throw Error('Incorrect JSON')
console.log('JSON verified',d.suggestedFilename())
console.log('PASS')
}catch(e){for(let f of p.frames())console.log((await f.locator('body').innerText({timeout:3000})).slice(-600));throw e}finally{await p.screenshot({path:'live.png'});await b.close()}
})()
