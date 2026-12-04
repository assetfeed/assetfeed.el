# assetfeed.el

Checks the active region or the current buffer with the AssetFeed AI Detector. It shows the AI-written share and the verdict in a `*AssetFeed*` buffer, and highlights the paragraphs the detector flagged.

## Install

Requires Emacs 27.1 or newer. With Emacs 30 or newer:

```elisp
(use-package assetfeed
  :vc (:url "https://github.com/assetfeed/assetfeed.el")
  :custom (assetfeed-api-key nil)) ; or set the ASSETFEED_API_KEY environment variable
```

On older versions, download `assetfeed.el` into a directory on your `load-path` and add `(require 'assetfeed)`.

## Use

1. Create an API key at [assetfeed.com/api-keys](https://assetfeed.com/api-keys?utm_source=assetfeed.el&utm_medium=readme). Set `ASSETFEED_API_KEY`, or customize `assetfeed-api-key`.
2. Run `M-x assetfeed-check` to check the whole buffer. With an active region, it checks only the region.
3. The `*AssetFeed*` buffer shows the AI-written share, the verdict and the flagged paragraphs. The same paragraphs are highlighted in your buffer; hover over one to see its AI score. Run `M-x assetfeed-clear` to remove the highlights.

The detector reads English text only and needs at least 50 words. The result is a probabilistic estimate, not proof. Paragraphs are the blocks of text separated by blank lines.

## Options

- `assetfeed-api-key`: your API key. When nil, the `ASSETFEED_API_KEY` environment variable is used.
- `assetfeed-timeout`: seconds to wait for the response (default 60).
- Faces `assetfeed-ai` and `assetfeed-unsure` style the highlighted paragraphs.

## Network use and privacy

- The text you check is sent to `https://api.assetfeed.com/api/v1/ai-detector/checks`. Nothing is sent until you run `assetfeed-check`.
- An AssetFeed API key is required. It is sent as a bearer token and is not written to disk by this package.
- Checks made with an API key are not stored and are not used for training, see the [inference data policy](https://assetfeed.com/inference-data-policy?utm_source=assetfeed.el&utm_medium=readme).
- Each check uses AssetFeed credits. A text that can't be scored, such as one that is too short or not in English, is not charged. Free accounts get 100 credits a month. Pricing: [assetfeed.com/pricing](https://assetfeed.com/pricing?utm_source=assetfeed.el&utm_medium=readme).
- To try the detector without a key, use the free check in the browser: [assetfeed.com/ai-content-detector](https://assetfeed.com/ai-content-detector?utm_source=assetfeed.el&utm_medium=readme).
- API details: [assetfeed.com/ai-content-detector/api](https://assetfeed.com/ai-content-detector/api?utm_source=assetfeed.el&utm_medium=readme). Privacy policy: [assetfeed.com/privacy-policy](https://assetfeed.com/privacy-policy?utm_source=assetfeed.el&utm_medium=readme).

## Develop

`emacs -Q --batch -L . -l test/assetfeed-test.el -f ert-run-tests-batch-and-exit` runs the tests with a mocked transport.

## License

MIT. Made by [AssetFeed](https://assetfeed.com?utm_source=assetfeed.el&utm_medium=readme).
