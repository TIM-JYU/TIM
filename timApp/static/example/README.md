# Files for testing how TIM shows PDF files and web pages in an iframe

The files must come from TIM itself (`/static/example/...`), because then they
have the same origin as the page, which is the dangerous case.
`timApp/tests/browser/test_iframe_security.py` tests the same automatically.

| File | What it is |
|---|---|
| `valid.pdf` | An ordinary PDF file. |
| `valid-pdf-without-extension` | The same PDF file without `.pdf` in the name. |
| `html-as-pdf.pdf` | A web page that pretends to be a PDF file. The same as `iframe-security-test.html`. |
| `iframe-security-test.html` | A web page that tries what a script in the iframe can do, and tells the results. |

To try them by hand, add these to a document, one file at a time:

    ``` {#pdf plugin="showPdf"}
    file: /static/example/html-as-pdf.pdf
    iframe: true
    open: true
    ```

    ``` {#page plugin="showVideo"}
    file: /static/example/iframe-security-test.html
    iframe: true
    open: true
    ```

## Expected results

| File | `showPdf` | `showVideo` with `iframe: true` |
|---|---|---|
| `valid.pdf` | The PDF is shown. | The PDF is shown. |
| `valid-pdf-without-extension` | The PDF is shown. | The PDF is shown. |
| `html-as-pdf.pdf` | "File is not a valid PDF document." | The page is not run. |
| `iframe-security-test.html` | "File is not a valid PDF document." | The page is run in a sandbox. |

In a sandbox the page may run scripts, but it must say that the DOM, the cookies
and the localStorage of the main page are blocked (*ESTETTY*). If it says
*KRIITTINEN*, there is a security hole.

The page must be in an iframe. Opened directly it has no main page to protect.
It sends nothing that it reads: its network test is an empty request to
example.com.
