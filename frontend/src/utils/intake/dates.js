/*
 * The dates of the upload forms, typed with numbers only: 03/2025 or 14/03/2025.
 *
 * The slashes are added while the user types. The backend checks that the date exists.
 */

export const DATE_PLACEHOLDER = { year_month: "MM/YYYY", date: "DD/MM/YYYY" };

// Number of digits of each part of the date.
const PART_SIZES = { year_month: [2, 4], date: [2, 2, 4] };

// Puts the slashes in what the user typed: "032025" and "3/2025" become "03/2025".
export function formatDateTyping(text, valueType) {
  const sizes = PART_SIZES[valueType];
  const groups = text
    .replace(/[^\d/\-. ]/g, "")
    .replace(/^\D+/, "")
    .split(/\D+/);
  let rest = groups.pop();
  const parts = groups
    .slice(0, sizes.length)
    .map((group, index) => group.slice(0, sizes[index]).padStart(2, "0"));
  // The digits after the last slash fill this part, then the next ones.
  do {
    const size = sizes[parts.length];
    if (!size) break;
    parts.push(rest.slice(0, size));
    rest = rest.slice(size);
  } while (rest);
  return parts.join("/");
}

// The backend and the calendar write 2025-03-14, the page writes 14/03/2025.
// A text that is not a complete date does not change: the backend will report it.
export function dateToApi(text) {
  return /^(\d{2}\/){1,2}\d{4}$/.test(text)
    ? text.split("/").reverse().join("-")
    : text;
}

export function dateFromApi(text) {
  return /^\d{4}(-\d{2}){1,2}$/.test(text)
    ? text.split("-").reverse().join("/")
    : text;
}
