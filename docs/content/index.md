---
title: Standalone examples
description: Use the open source FlowRun flowchart editor in your own web page, without flowrun.io
pagination:
  enabled: false
---

# FlowRun standalone examples

FlowRun is a flowchart editor that runs in the browser.
You can put it in **your own web page** with some HTML, CSS and JavaScript files.

The pages here use only those files.
They don't use [flowrun.io](https://flowrun.io), which is a separate hosted service with accounts and saved programs.
There is no account and no server: programs run in the visitor's browser, and they are not uploaded anywhere.

## Examples

Every example is live, and shows the exact code it uses.

| I want to... | Example |
|---|---|
| let people draw a flowchart from scratch | [Blank editor](/demos/blank.html) |
| put my own program in a page | [Embed a program](/demos/embed.html) |
| show a program that can be run, but not changed | [Read-only](/demos/readonly.html) |
| give an exercise, and limit what can be used | [Restricted](/demos/restricted.html) |
| choose which panels are visible | [Panels and layout](/demos/layout.html) |
| load, save and style programs from my own code | [JavaScript API](/demos/javascript.html) |
| share a program as a link | [Open a program from a link](/demos/link.html) |

## Setup

Start from the [starter page](/starter.html): a complete page with a blank editor.
<a href="/starter.html" download="flowrun-starter.html">Download it</a>, open it in your browser, and then change it by following the examples.

A page needs three things:

1. the FlowRun **styles and scripts**
2. the `<template id="flowrun-template">` element, which holds the HTML of the editor. Copy it from the starter page
3. a `<div class="flowrun-instance"></div>` with a height, wherever you want an editor

When the page loads, FlowRun fills every `flowrun-instance` with an editor.

## Host the files yourself

The starter page loads FlowRun from this site, which is handy for trying it out.
These files change whenever FlowRun does, so for a real page copy them to your own site.
Save each of these, and keep the folders as they are:

| File | Purpose |
|---|---|
| [`scripts/main.js`](/scripts/main.js) | FlowRun itself |
| [`flowrun.css`](/flowrun.css) | editor styles; colors are CSS variables at the top |
| [`vendor/graphviz.umd.js`](/vendor/graphviz.umd.js), [`vendor/d3.min.js`](/vendor/d3.min.js), [`vendor/d3-graphviz.min.js`](/vendor/d3-graphviz.min.js) | flowchart drawing |
| [`vendor/prism.js`](/vendor/prism.js), [`vendor/prism.css`](/vendor/prism.css) | highlighting of generated code |
| [`vendor/toastify-js.js`](/vendor/toastify-js.js), [`vendor/toastify.min.css`](/vendor/toastify.min.css) | popup messages |
| [`vendor/material-icons.css`](/vendor/material-icons.css), [`vendor/materialicons.woff2`](/vendor/materialicons.woff2) | button icons |

Take the `<template>` from the starter page at the same time as `main.js`, because they have to match.

## Class names

Add these to the `flowrun-instance` element:

| Class | Effect |
|---|---|
| `flowrun-readonly` | the program can be run, but not changed |
| `flowrun-restricted` | the program can be changed, but not replaced with another one |
| `flowrun-layout-...` | a fixed set of panels, see [Panels and layout](/demos/layout.html) |
| `flowrun--hidden` | hides the program's JSON until the editor is ready |
| `flowrun-manual` | FlowRun skips this element, so you can create the editor [from JavaScript](/demos/javascript.html) |
