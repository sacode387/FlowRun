---
title: Open a program from a link
description: Share a FlowRun program as a link, with the whole program inside the URL
layout: demo.html
---

{% set example %}<p>
  <button id="copy-link">Copy link to this program</button>
  <span id="message" role="status"></span>
</p>
<div id="linked-editor" class="flowrun-instance flowrun-manual"></div>

<script>
// JSON text -> compressed, URL-safe text
async function encodeProgram(json) {
  const compressed = new Blob([json]).stream().pipeThrough(new CompressionStream("deflate-raw"));
  const bytes = new Uint8Array(await new Response(compressed).arrayBuffer());
  const binary = Array.from(bytes, b => String.fromCharCode(b)).join("");
  return btoa(binary).replaceAll("+", "-").replaceAll("/", "_").replaceAll("=", "");
}

// and back
async function decodeProgram(text) {
  const binary = atob(text.replaceAll("-", "+").replaceAll("_", "/"));
  const bytes = Uint8Array.from(binary, c => c.charCodeAt(0));
  const json = new Blob([bytes]).stream().pipeThrough(new DecompressionStream("deflate-raw"));
  return new Response(json).text();
}

window.addEventListener("load", async () => {
  const element = document.getElementById("linked-editor");
  const message = document.getElementById("message");
  const theme = FlowRunThemeObj.default.withFontName("Courier Prime");
  let editor;

  try {
    const encoded = new URLSearchParams(location.hash.slice(1)).get("program");
    const json = encoded ? await decodeProgram(encoded) : null;
    editor = new FlowRunEditor(element, theme, json);
  } catch (error) {
    message.textContent = "The link does not contain a valid program.";
    element.textContent = "";
    editor = new FlowRunEditor(element, theme);
  }

  document.getElementById("copy-link").onclick = async () => {
    const url = new URL(location.href);
    url.hash = "program=" + await encodeProgram(editor.json());
    await navigator.clipboard.writeText(url.href);
    message.textContent = "Link copied.";
  };
});

// opening another link in the same tab only changes the part after #
window.addEventListener("hashchange", () => location.reload());
</script>{% endset %}

# Open a program from a link

The whole program is inside the link, in the part after `#`.
Browsers don't send that part to the server, so nothing is stored and nobody needs an account.
A teacher can prepare a program and send the link to the class.

## Code

```html
{{ example }}
```

This goes into a page that has the FlowRun files, see [Setup](/#setup).

- The program is JSON, compressed with raw deflate and written as base64url. Another program can make these links too, in any language that has those two.
- Everyone who opens the link gets their own copy. Their changes don't come back to you, unless they send you a new link.
- Large programs make long links, and some chat and email apps cut them off.
- Add `flowrun-readonly` or `flowrun-restricted` to the element to limit [what visitors can do](/#class-names).

## Demo

Try <a href="#program=dZFbS8QwEIX_yjKvVth6hT55Q1kQBYV9kUViO3aDbRLSyZZS-t-dpKXdCD41J2fmmzNpD7KADCqpfk4bV0MCStTIN-9B5Fp9yxKyHiqh-Aumo71W7DR73T6hutcFV5N1OCRQC6l8rRXtxlODnomTMsKyJrQNZB-7BMh4c6s5B1NJENaoyJs93FAX3DssQ--c9TOFIVn8B8wrYTGqOFsmj4uNgzaKsETrS5Wkraicv11HuEdtn7U2Ee6c1UHYl5Eox6yW-JwGVm6nIyrfk675-KWLzr_HQrn4f8fbppFlvOTl3xUOU1xWq5OVhGE3HOd-dWQcRYiruMsDsWVn_mlL9xuSs3GA6zDhFw">a link with a sample program</a>, or draw your own and copy its link.

{{ example }}

## Show it inside another page

With a page like this one on your site, any other page can show a program in a frame, without the FlowRun files:

```html
<iframe src="https://example.com/flowchart.html#program=..."
        width="100%" height="700"
        allow="clipboard-read; clipboard-write"></iframe>
```

`allow` is needed for the copy and paste buttons.
