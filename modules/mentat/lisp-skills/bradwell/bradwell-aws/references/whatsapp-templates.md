# Read when checking or copying WhatsApp templates

- aws socialmessaging list-linked-whatsapp-business-accounts gives the
  WABA's AWS id (waba-...), which the other calls take as --id, and its
  Meta wabaId.
- list-whatsapp-message-templates --id ID shows each template's name,
  status, language, category and metaTemplateId.
  get-whatsapp-message-template --id ID --meta-template-id MID returns the
  approved components, to compare against what the code sends.
- The AWS list shows submitted templates with status PENDING; one that
  is missing was never submitted through AWS, so check WhatsApp Manager
  before calling it absent.
- Meta approves templates per WABA, and a send matches the template by
  name and language in the sending number's WABA only, so each
  environment needs its own approved copy even when another WABA's
  identical one is APPROVED. To copy one, write the source's name,
  language, category, components and parameter_format from
  get-whatsapp-message-template into a temp file with python3 -I and pass
  it to create-whatsapp-message-template --id TARGET-ID
  --template-definition fileb://PATH; it returns PENDING, and approval
  can take a day or more.
- Submitting templates and sending messages to real numbers need Bob's
  approval.
