export const esc = s => String(s).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;');

/** The JSON answer of one of the plugin's routes. A `body` makes it a POST. */
export const ask = async (path, body) => {
  const answer = await fetch(path, body && { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify(body) });
  const value = await answer.json();
  if (!answer.ok) throw new Error(value.error);
  return value;
};

/** Whether the words look like they are about security, which others shouldn't see. */
export const isSensitive = words => /secur|\bCVE\b|\btokens?\b|\bXSS\b|password|credential|vulnerab|break out of|escape data/i.test(words);
