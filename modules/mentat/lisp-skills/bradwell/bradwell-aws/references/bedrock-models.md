# Read before trusting or pricing a Bedrock model ID

- Before trusting a new or changed model ID, such as in a fallback chain,
  allowlist or overlay env, check both accounts serve it: aws bedrock
  list-foundation-models --by-provider openai (or anthropic) and
  list-inference-profiles, in us-east-1 for each profile. Code calls the
  us. geo profile, so both the base ID and us.ID must appear.
- Check pricing against the AWS model card,
  docs.aws.amazon.com/bedrock/latest/userguide/model-card-PROVIDER-ID.html
  (dots in the ID become hyphens); strip tags with python3 -I and read the
  text around input tokens for the Geo CRIS short- and long-context rates.
- To find a model ID set outside the repository, scan the SSM
  parameters under /bradwell/ with get-parameters-by-path --recursive
  --with-decryption piped to python3 -I that prints only parameter names
  and keys whose value contains the ID, never other values.
