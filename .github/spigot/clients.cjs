// One real protocol connection per backend for Velocity plugin messages.
const mc = require('minecraft-protocol')
let joined = 0
let disconnected = 0
let stopping = false
const clients = ['alpha', 'beta'].map((name, i) => {
  const client = mc.createClient({
    host: '127.0.0.1', port: 25565, fakeHost: name + '.test',
    username: 'Carrier' + i, auth: 'offline', version: '1.21.8'
  })
  client.once('login', () => {
    if (++joined === 2) console.log('Clients ready')
  })
  client.on('error', console.error)
  client.once('end', reason => {
    if (!stopping) {
      console.error(reason)
      process.exit(1)
    }
    // Protocol timers can outlive both closed sockets.
    if (++disconnected === 2) process.exit(0)
  })
  return client
})
const input = require('node:readline').createInterface({ input: process.stdin })
input.on('line', command => {
  if (command === 'switch') {
    clients[0].chat('/server beta')
    return
  }
  if (command !== 'stop') throw new Error('Unexpected command')
  stopping = true
  clients.forEach(c => c.end())
  input.close()
})
