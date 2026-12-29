document.addEventListener('DOMContentLoaded', function () {
  const script = document.getElementsByTagName('script')[0]
  const root = script.getAttribute('src').replace('feed.js', '')
  const subtitle = document.getElementsByTagName('subtitle')[0].innerHTML
  const author = document.getElementsByTagName('name')[0].innerHTML
  const year = new Date().getFullYear()
  const entries = document.getElementsByTagName('entry')
  let items = ''

  for (const e of entries) {
    const link = e.getElementsByTagName('link')[0].getAttribute('href')
    const heading = e.getElementsByTagName('title')[0].innerHTML
    const date = e.getElementsByTagName('updated')[0].textContent.slice(0, 10)
    const content = e.getElementsByTagName('content')[0].textContent
    items += `
      <details>
        <summary><a href="${link}">${heading}</a> (${date})</summary>
        ${content}
      </details>
    `
  }

  const html = `
    <!DOCTYPE html>
    <html lang="en">
      <head>
        <meta name="viewport" content="width=device-width, initial-scale=1">
        <title>${subtitle}</title>
        <link rel="stylesheet" href="${root}css/main.css">
        <link rel="stylesheet" href="${root}css/extra.css">
        <style>details { margin: 1em 0 }</style>
      </head>
      <body>
        <h1>${subtitle}</h1>
        <div>(${entries.length} items)</div>
        <p>
          This is an Atom news feed.  It is meant to be read using a
          feed reader application rather than viewed directly in a web
          browser.  To use it, copy this document's URL from your
          browser's address bar and add it to your feed reader.
        </p>
        ${items}
        <footer>
          <hr>
          <nav>
            <a href="${root}index.html">Home</a>
            <a href="${root}links.html">Links</a>
            <a href="${root}about.html">About</a>
            <a href="https://codeberg.org/susam">Codeberg</a>
            <a href="https://mastodon.social/@susam">Mastodon</a>
          </nav>
          <p>&copy; 2001–${year} ${author}</p>
        </footer>
      </body>
    </html>
  `
  const doc = new DOMParser().parseFromString(html, 'text/html')
  document.documentElement.replaceWith(doc.documentElement)
})
