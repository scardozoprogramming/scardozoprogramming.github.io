from playwright.sync_api import sync_playwright
import os
from pathlib import Path
Path('artifacts').mkdir(exist_ok=True)
base='http://127.0.0.1:8765'
paths=['index.html','torneo.html','cambio-parejas.html','liga.html','americano/index.html','americano/jugar.html','americano/rotacion/index.html']
with sync_playwright() as p:
 b=p.chromium.launch(executable_path=os.environ.get('CHROME_BIN') or None,args=['--no-sandbox'])
 context=b.new_context(viewport={'width':1366,'height':900})
 page=context.new_page();errors=[];http=[]
 page.on('pageerror',lambda e: errors.append(str(e)))
 page.on('console',lambda msg:errors.append(msg.text) if msg.type=='error' else None)
 page.on('response',lambda r:http.append((r.status,r.url)) if r.status>=400 else None)
 for route in paths:
  page.goto(base+'/'+route);page.wait_for_timeout(100)
  assert page.locator('.theme-switch').count()==1,route
  if route=='index.html':
   page.locator('[data-theme-option=night]').click();assert page.locator('html').get_attribute('data-theme')=='night'
  assert page.locator('html').get_attribute('data-theme')=='night',route
  for width in [1366,820,390,320]:
   page.set_viewport_size({'width':width,'height':900})
   page.evaluate('window.scrollTo(0,0)')
   page.wait_for_timeout(75)
   overflow=page.evaluate('document.documentElement.scrollWidth-innerWidth')
   print(route,width,'noche overflow',overflow,flush=True)
   assert overflow<=1,(route,width,overflow)
   if width==390: page.screenshot(path='artifacts/smoke-'+route.replace('/','-')+'-night.png')
  page.locator('[data-theme-option=day]').click()
  assert page.locator('html').get_attribute('data-theme')=='day'
  if route!='americano/rotacion/index.html':
   page.locator('[data-language=en]').click()
   assert page.locator('html').get_attribute('lang')=='en'
   page.locator('[data-language=es]').click()
  page.locator('[data-theme-option=night]').click()
  page.set_viewport_size({'width':1366,'height':900})
 print('console/page errors:',errors,'HTTP errors:',http,flush=True)
 assert not errors and not http
 b.close()
