from playwright.sync_api import sync_playwright
from pathlib import Path
import json, os
Path("artifacts").mkdir(exist_ok=True)
base="http://127.0.0.1:8765"
with sync_playwright() as p:
 b=p.chromium.launch(executable_path=os.environ.get('CHROME_BIN') or None,args=['--no-sandbox'])
 page=b.new_page(viewport={'width':1366,'height':900},accept_downloads=True)
 errors=[]
 page.on('pageerror',lambda e: errors.append(str(e)))
 page.on('console',lambda msg:errors.append(msg.text) if msg.type=='error' else None)
 page.on('dialog',lambda d:d.accept())
 page.goto(base+'/cambio-parejas.html')
 page.get_by_role('link',name='Organizar rotación fija').click()
 page.wait_for_selector('#rf-app[aria-busy=false]')
 page.screenshot(path='artifacts/setup.png',full_page=True)
 page.get_by_role('button',name='Cargar caso de prueba de 24').click()
 assert page.get_by_text('24 registrados',exact=False).count()==1
 page.locator('[data-player="24"][data-field="gender"]').select_option('m')
 page.get_by_role('button',name='Continuar a pistas').click()
 page.get_by_role('button',name='Continuar al sorteo').click()
 page.locator('#rf-seed').fill('12345')
 page.get_by_role('button',name='Realizar sorteo').click()
 page.get_by_role('button',name='Confirmar grupos y generar rondas').click()
 assert page.get_by_text('72',exact=True).count()>0
 assert page.locator('.rf-court').count()==6
 page.screenshot(path='artifacts/preview.png',full_page=True)
 page.get_by_role('button',name='Confirmar calendario e iniciar competición').click()
 page.get_by_role('button',name='Iniciar ronda 1',exact=True).click()
 page.get_by_role('button',name='Pausar',exact=True).click()
 assert 'Pausa' in page.locator('#rf-clock').inner_text()
 page.get_by_role('button',name='Reanudar').click()
 for i in range(6):
  form=page.locator('.rf-scoreform').first
  form.locator('input[name=a0]').fill('21')
  form.locator('input[name=b0]').fill('17')
  form.get_by_role('button',name='Guardar resultado').click()
 assert page.get_by_text('Todos los resultados de la ronda 1',exact=False).count()==1
 page.get_by_role('button',name='Finalizar ronda').click()
 assert page.get_by_text('Primera vuelta completada',exact=False).count()==1
 page.get_by_role('button',name='Clasificaciones',exact=True).click()
 assert page.locator('.rf-table tbody tr').count()==24
 page.screenshot(path='artifacts/ranking.png',full_page=True)
 page.get_by_role('button',name='Excel y datos').click()
 with page.expect_download() as info: page.get_by_role('button',name='CSV · informe completo').click()
 info.value.save_as('artifacts/browser-export.csv')
 with page.expect_download() as info: page.get_by_role('button',name='Descargar Excel').click()
 info.value.save_as('artifacts/browser-export.xlsx')
 with page.expect_download() as info: page.get_by_role('button',name='Copia JSON',exact=True).last.click()
 info.value.save_as('artifacts/browser-export.json')
 page.reload()
 assert page.get_by_role('button',name='Excel y datos').get_attribute('aria-current')=='page'
 page.get_by_role('button',name='Rondas',exact=True).click()
 page.set_viewport_size({'width':390,'height':844})
 page.evaluate('window.scrollTo(0,0)')
 page.screenshot(path='artifacts/mobile.png',full_page=True)
 assert page.evaluate('document.documentElement.scrollWidth <= innerWidth+1')
 page.get_by_role('button',name='Participantes y pistas').click()
 page.locator('[data-player="2"][data-field="status"]').select_option('absent')
 page.get_by_role('button',name='Recalcular rondas pendientes').click()
 page.get_by_role('button',name='Rondas',exact=True).click()
 assert page.locator('.rf-court').count()==5
 page.get_by_role('button',name='Excel y datos').click()
 page.locator('#rf-backup-file').set_input_files('artifacts/browser-export.json')
 page.wait_for_timeout(300)
 assert page.evaluate('JSON.parse(localStorage.getItem("volleyplaya.fixed-rotation.v1")).data.rounds[0].matches.filter(m=>m.status==="done").length')==6
 print('Browser workflow complete. Errors:',errors)
 assert not errors,errors
 b.close()
