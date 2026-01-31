# ascii-if-hs

Haskell + Scotty web app that renders the same custom `story.txt` format.

## Run

```sh
stack run
```

Then open `http://localhost:3000`.

## Story format

Same as the C version:

- `::node id=NAME`
- `::text` ... `::endtext`
- `::art` ... `::endart`
- `::choice LABEL -> TARGET_ID`
- `::endnode` optional

## Notes

- If `start` exists, `/` loads it.
- Choices are rendered as hyperlinks.
- ASCII art is rendered in a `<pre>` block.
