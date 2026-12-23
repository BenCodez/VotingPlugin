// Play the same offline account that just received a network vote.
const bot = require('mineflayer').createBot({
  host: '127.0.0.1', port: 25566, username: 'ShopTester', auth: 'offline', version: '1.21.8'
})
let stopping = false
bot.once('spawn', () => console.log('Player ready'))
bot.on('messagestr', message => console.log('Chat:', message))
bot.on('kicked', console.error)
bot.on('end', () => process.exit(stopping ? 0 : 1))
bot.once('windowOpen', async window => {
  const item = window.slots.slice(0, window.inventoryStart).find(i => i?.name === 'diamond')
  if (!item) throw new Error('Shop diamond missing')
  await bot.clickWindow(item.slot, 0, 0)
  console.log('Clicked diamond')
})
require('node:readline').createInterface({ input: process.stdin }).on('line', line => {
  if (line === 'shop') bot.chat('/vote shop')
  else if (line === 'stop') {
    stopping = true
    bot.quit()
  } else throw new Error('Unexpected client command')
})
