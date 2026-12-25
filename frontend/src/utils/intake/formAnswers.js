/*
 * The answers of a form, as the page keeps them and as the backend wants them.
 *
 * The page keeps what the user typed: { values, units, points }, where values and
 * units are stored by field. The backend wants { field: { value, unit } }.
 * Nothing is checked here: the backend does it.
 */
import { dateFromApi, dateToApi } from "@/utils/intake/dates.js";

export const makeEmptyForm = () => ({ values: {}, units: {}, points: [] });

const isDate = (field) => ["year_month", "date"].includes(field.value_type);

const isBlank = (text) => String(text ?? "").trim() === "";

// The unit shown next to a field: the one chosen by the user, or the unit that we store.
export function getChosenUnit(form, field, symbols) {
  const chosen = form.units[field.key];
  return symbols.includes(chosen) ? chosen : symbols[0];
}

// The empty fields are not sent. getSymbols(field) returns the units offered.
export function toApiAnswers(form, fields, getSymbols) {
  const answers = {};
  for (const field of fields) {
    let value = form.values[field.key];
    if (field.value_type === "point_list") {
      const points = form.points.filter(({ x, y }) => !isBlank(x + y));
      if (points.length === 0) continue;
      value = points.map(({ x, y }) => [x, y]);
    } else if (isBlank(value)) {
      continue;
    } else if (isDate(field)) {
      value = dateToApi(value);
    }
    const unit = getChosenUnit(form, field, getSymbols(field)) ?? null;
    answers[field.key] = { value, unit };
  }
  return answers;
}

// Fills a form with the answers of a draft, when the user comes back.
export function fromApiAnswers(answers, fields) {
  const form = makeEmptyForm();
  for (const field of fields) {
    const { value, unit } = answers[field.key] ?? {};
    if (field.value_type === "point_list") {
      form.points = (value ?? []).map(([x, y]) => ({ x, y }));
    } else if (!isBlank(value)) {
      form.values[field.key] = isDate(field) ? dateFromApi(value) : value;
    }
    if (unit) form.units[field.key] = unit;
  }
  return form;
}
