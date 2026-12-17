# Check changed defaults of replaced entry points

Typecheck and tests miss changed defaults, so diff every replaced entry
point's defaults. Effect 4:
- ConfigProvider.fromEnv treats empty variables as absent: empty flags take
  withDefault and empty required strings fail. Pass
  { preserveEmptyStrings: true } from one shared helper and test an
  explicitly empty variable.
- HttpRouter.serve logs every request (including health probes) and the
  listen address unless disableLogger: true; drop HttpServer.withLogAddress
  to avoid duplicates.
