# Untrusted files in Bradwell

Where user-supplied bytes enter, get parsed, stored, scanned and served.
Paths are relative to the monorepo root; confirm each against current code.

## Write boundaries

- `FilesService.storeFile` (`services/files/src/files/files.service.ts`):
  web and chat uploads (`POST /files`), Vault batch uploads, skill
  documents, Outlook add-in attachments, email and WhatsApp channel
  uploads, and attachments unpacked from `.eml`/`.msg`, which recurse
  through it. Buffers the whole file (Multer memory storage).
- `ScopedStorageService.upload` (`services/files/src/scoped-storage/`):
  real estate, diligence and other scoped features. Streams to S3, keeps
  only the first 1 KB, and already has per-scope extension and
  content-type allowlists plus `mimeFromSignature` magic-byte checks.
- `S3ClientWrapper.saveFile` / `saveFileWithId`: server-generated files
  (docx and pptx agents, proposal reviews, diligence working copies).
- agents-service Fischer artifact store writes to S3 directly.
- Clients have no presigned direct-to-S3 upload path.

## Server-side parsers

Native code, where an exploit can run code with the pod's credentials:
- LibreOffice in the files pod (`services/files/src/conversion/`):
  legacy formats to OOXML at upload, and pptx/xlsx/rtf to PDF for
  previews. The files pod can reach every user's S3 objects and the DB.
- Poppler (`pdf2image`) and Pillow in knowledge-py.

Memory-safe, where the realistic risk is denial of service (zip bombs,
huge XML): pypdf, pdfplumber/pdfminer, python-docx, python-pptx, openpyxl,
python-calamine, aspose-email-foss and BeautifulSoup in knowledge-py;
ExcelJS, zip handling and the DOCX pipeline in the files service.

Google Document AI, Reducto and Google Speech parse on their own side.

## Scanning

GuardDuty Malware Protection for S3 runs asynchronously and tags objects
with `GuardDutyMalwareScanStatus`. `ScopedStorageService.scanStatus` maps
the tag to available, pending_scan, rejected or failed and gates
downloads. Check which buckets have plans with the bradwell-aws skill.
A scan verdict arrives after extraction may already have run, so removing
a flagged file must also remove its extracted content and embeddings
(`KnowledgeClientService.deleteFileContent`).

## Serving

- Downloads use `Content-Disposition: attachment` (`content-disposition.ts`)
  with the stored content type; helmet and CloudFront add
  `X-Content-Type-Options: nosniff`; helmet's default CSP (`script-src
  'self'`) is on every NestJS response via `services-common` bootstrap.
  Files are served from the app origin.
- APIs accept only `Authorization: Bearer` (no cookie or query-token auth,
  no presigned URLs), so the browser never opens a file endpoint as a page;
  the client fetches bytes with JS. Response headers such as
  `CSP: sandbox` are defense in depth there, not the main control.
- `preview.pdf` is inline only for PDFs the server converted itself.
- Client viewers: react-pdf (pdf.js without a scripting sandbox, so PDF
  JavaScript does not run; `PdfViewer` passes `isEvalSupported: false`),
  HTML in an iframe sandboxed without `allow-scripts`, images through
  `<img>`. A blob URL opened with `window.open` or as a top-level page
  carries the app origin, so it is the riskiest pattern: grep
  `client/src` for `createObjectURL` and check that each use is an
  `<a download>`, media element or sandboxed viewer.

## Limits

`MAX_FILE_SIZE_BYTES` comes from `packages/file-limits`; channel uploads
cap at 25 MB. Look for per-user upload rate limits in the app
(`@nestjs/throttler`) and WAF rate-based rules under `infrastructure/`.
