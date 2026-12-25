// Writes a date and its time, for example "25.12.26 14:30".
export function formatDate(date) {
  return date.toLocaleString("fr-CH", {
    dateStyle: "short",
    timeStyle: "short",
  });
}
