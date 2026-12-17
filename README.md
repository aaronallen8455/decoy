# decoy :duck:

## Summary
Run a server that returns mock responses for use in testing. New response
configuration can be added dynamically so that test data needn't exist solely
in static files. Responses use mustache templating with access to variables
from JSON request bodies, URL parameters, and query string arguments.

## Basic usage
Decoy can be used as either a standalone executable or as a Haskell library.

### Executable
The Decoy executable starts a mock server. It accepts the following options:

- `-p, --port PORT`: the port to listen on (defaults to 9000).
- `-f, --rules-file FILE`: a file containing an array of rule specifications
  to load on startup. Can be given multiple times.
- `-q, --quiet`: suppress all logging.
- `-v, --verbose`: log all requests and responses.

### Library
Haskell projects can take advantage of the API for manipulating running server
instances without making network calls. See the library's haddock documentation
for details on the available functionality.

## Mock server usage
A Decoy server consists of a set of rules, each of which corresponds to an
endpoint with a specific response and further conditions that must be met for
the rule to be matched by a request. Rules can be supplied to the server by
giving it the path to a static file containing JSON specifications for rules or
by adding rules to server dynamically while it is running.

To add rules dynamically, send a post request to the `_add-rules` endpoint
with an array of JSON specifications for the rules to be added as the request
body. The response will be a JSON array of the IDs assigned to those rules in
the order they were sent. For example, if the server is running on port 9000,
the request would be sent to `http://localhost:9000/_add-rules`. The JSON for
specifying a rule is outlined below.

Rules can be removed from a server using the `_remove-rules` endpoint, which
takes as the request body either an array of rule IDs or a single rule ID. IDs
are never reused, so a stale ID can't remove a different rule.

The server can be reset to its initial state by hitting the `_reset` endpoint.
This removes all rules and modifiers, reloads the rules files, clears captured
requests, and reloads any cached template files.

### Matching
- If a rule specifies a response `contentType`, the request's `Accept` header
  must accept it. Requests without an `Accept` header, or that accept `*/*` or
  a matching `type/*`, also match.
- Request methods are matched case-insensitively.
- If a query param is repeated, a query rule matches if any of its values
  match. Templates and captured requests use the first value.
- If a request's `Content-Type` contains `json` but its body isn't valid JSON,
  the body is treated as non-JSON: body rules with a `jsonPathOpts` won't match
  it.

### Modifiers
Modifiers apply a [JSON patch](https://jsonpatch.com) to the responses of
matching rules, which is useful for tweaking a response for a specific test
scenario. Add them by sending an array of modifier specifications to the
`_add-modifiers` endpoint, which responds with an array of the assigned
modifier IDs. Remove them with `_remove-modifiers`, which takes either an array
of modifier IDs or a single ID. A modifier has the form:

```json
{
  "matcher": { "type": "request", "value": { "path": "users/:userId" } },
  "jsonPatch": [{ "op": "add", "path": "/admin", "value": true }]
}
```

The `matcher` is either `{"type": "request", "value": <request>}`, where
`<request>` has the same form as a rule's `request` object, or
`{"type": "rule_id", "value": <ruleId>}`, which matches requests that match the
rule with that ID. Modifiers only apply to JSON responses; if a patch can't be
applied, the unmodified response is returned and an error is logged.

### Capturing requests
A rule's `request` object can include a `captureRequest` field so that requests
matching that rule are retained, allowing tests to assert against them:

```json
"captureRequest": { "endpointIdentifier": "createUser", "pathToKey": "$.body.userId" }
```

Modifiers that use a `request` matcher can also specify `captureRequest`, in
which case requests that the modifier is applied to are captured. Path params
are named according to the modifier's path.

Each captured request is a JSON object of the form:

```json
{
  "method": "POST",
  "path": "/users/123",
  "pathParams": { "userId": "123" },
  "query": { "flag": null, "q": "1" },
  "headers": { "content-type": "application/json" },
  "body": { "userId": "abc" }
}
```

Header names are lowercased and values of repeated headers are joined with
`", "`. Bodies are only parsed as JSON if the request's `Content-Type` contains
`json` and the body is valid JSON; otherwise they are represented as JSON
strings, or `null` if empty.

- `GET _captured-requests/<endpointIdentifier>` returns a JSON array of all
  requests captured under that identifier, in the order they were received.
- `GET _captured-requests/<endpointIdentifier>/<key>` returns only the requests
  whose value at `pathToKey` equals `<key>`. `pathToKey` is a JSON path into
  the captured request object above, e.g. `$.body.userId` or `$.query.id`.
  Non-string values are matched by their JSON encoding (e.g. `5` or `true`). If
  the path matches multiple values, the request is retrievable by each of them.

Captured requests are retained until cleared:

- `_clear-captured-requests/<endpointIdentifier>` clears the requests captured
  under that identifier.
- `_clear-captured-requests` clears all captured requests.
- Resetting the server also clears all captured requests.

Clearing captured requests doesn't affect rules or modifiers. Library users can
use `getCapturedRequests`, `getCapturedRequestsByKey`, `clearCapturedRequests`,
and `clearAllCapturedRequests`.

## Rule specification
The [JSON schema](https://json-schema.org) for the rule specification object
can be found [here](./rule_spec.schema.json).
