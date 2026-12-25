// Returns a message for the user when the backend refuses a request, or does not answer.
export function describeError(error) {
  const detail = error.body?.detail;
  if (typeof detail === "string") return detail;
  return "The server does not answer correctly. Please try again.";
}
