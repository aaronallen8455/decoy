# decoy :duck:

## Summary
Run a server that returns mock responses for use in testing. New response
configuration can be added dynamically so that test data needn't exist solely
in static files. Responses use mustache templating with access to variables
from JSON request bodies, URL parameters, and query string arguments.

## Basic usage
Decoy can used as either a standalone executable or as a Haskell library.

### Executable
The Decoy exectuable starts a mock server on the port specified by the
`DECOY_PORT` environment variable (defaults to 9000 if not specified). You can
also supply a path to one or more files containing rule specifications via the
`DECOY_RULE_FILES` environment variable. Multiple files can be specified using
whitespace separation.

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

To add a rules dynamically, send a post request to the `_add-rules` endpoint
with an array of JSON specifications for the rules to be added as the request
body. The response will be a JSON array of the IDs assigned to those rules in
the order they were sent. For example, if the server is running on port 9000,
the request would be sent to `http://localhost:9000/_add-rules`. The JSON for
specifying a rule is outlined below.

Rules can be removed from a server using the `_remove-rules`
endpoint which take as the request body an array of rule IDs or a single rule
ID respectively.

The server can be reset to to its initial state by hitting the `_reset` endpoint.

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
`json`; otherwise they are represented as JSON strings, or `null` if empty.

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
