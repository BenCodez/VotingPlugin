// One offline account that joins and stays until told to stop.
const mc = require('minecraft-protocol')
let stopping = false
const client = mc.createClient({
  host: '127.0.0.1', port: Number(process.argv[2]), username: process.argv[3], auth: 'offline', version: '1.21.8'
})
client.once('login', () => console.log('Player ready'))
client.on('error', console.error)
client.once('end', reason => {
  if (!stopping) console.error(reason)
  process.exit(stopping ? 0 : 1)
})
require('node:readline').createInterface({ input: process.stdin }).on('line', line => {
  if (line !== 'stop') throw new Error('Unexpected command')
  stopping = true
  client.end()
})
