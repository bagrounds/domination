import { test } from 'node:test'
import assert from 'node:assert/strict'
import { readLimitedBody } from '../src/body.js'

const request = body => new Request('https://mailbox.example/', { method: 'POST', body })

test('bounded request body reader returns valid UTF-8 within its byte limit', async () => {
  assert.equal(await readLimitedBody(request('{"room":"é"}'), 14), '{"room":"é"}')
  assert.equal(await readLimitedBody(request('{"room":"é"}'), 12), null)
})

test('bounded request body reader rejects invalid UTF-8 and missing content', async () => {
  const invalid = new Request('https://mailbox.example/', {
    method: 'POST',
    body: new Uint8Array([0xff]),
  })
  assert.equal(await readLimitedBody(invalid, 8), '')
  assert.equal(await readLimitedBody(new Request('https://mailbox.example/'), 8), '')
})
