# Pull Playground

The playground is a web page to try the patterns, without installing anything. It is at [pattern.flybot.sg](https://pattern.flybot.sg).

You write a pattern, or pick one of the examples, and click Execute to see the value of each variable.

It has two modes:

- **Sandbox** runs in your browser, with some example data. You can also create, update and delete, and click Reset to start again.
- **Remote** sends the pattern to a real server. By default it is our website, [flybot.sg](../flybot-site), where you can read the posts.

## Run it on your machine

You need [Babashka](https://github.com/babashka/babashka), Clojure and Node. Install the JavaScript dependencies once:

```bash
cd examples/pull-playground
npm install
```

Then, from the root of the repository, run this and open http://localhost:3001:

```bash
bb serve examples/pull-playground
```

To use the remote mode, start the example server too, and set the URL to `http://localhost:8081/api` in the page:

```bash
bb server examples/pull-playground
```

## Deployment

Change the version in `resources/version.edn`, merge it, then run this. The CI does the rest:

```bash
bb tag examples/pull-playground
```
