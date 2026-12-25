<!-- The answers of one form, to read before the submission. The empty fields are not shown. -->
<template>
  <v-row dense>
    <v-col v-for="{ title, lines } in sections" :key="title" cols="12" md="6">
      <div class="text-subtitle-2">{{ title }}</div>
      <v-simple-table dense>
        <tbody>
          <tr v-for="{ key, label, text } in lines" :key="key">
            <td class="text--secondary label">{{ label }}</td>
            <td>{{ text }}</td>
          </tr>
        </tbody>
      </v-simple-table>
    </v-col>
  </v-row>
</template>

<script>
import { dateFromApi } from "@/utils/intake/dates.js";
import { mapGetters } from "vuex";

export default {
  name: "ReviewAnswers",
  props: {
    // The name of the form in the store: "experiment" or the id of a specimen.
    formRef: { type: String, required: true },
    fields: { type: Array, required: true },
    visibleKeys: { type: Array, required: true },
  },
  computed: {
    ...mapGetters("intake", ["getAnswers"]),
    sections() {
      const answers = this.getAnswers(this.formRef);
      const sections = {};
      for (const field of this.fields) {
        const { key, label, section } = field;
        if (!answers[key] || !this.visibleKeys.includes(key)) continue;
        sections[section] = sections[section] ?? { title: section, lines: [] };
        const text = this.describe(field, answers[key]);
        sections[section].lines.push({ key, label, text });
      }
      return Object.values(sections);
    },
  },
  methods: {
    describe({ options, value_type: type }, { value, unit }) {
      if (options)
        return options.find((option) => option.value === value)?.label ?? value;
      if (type === "boolean") return value === "yes" ? "Yes" : "No";
      if (type === "date" || type === "year_month") return dateFromApi(value);
      const text =
        type === "point_list"
          ? value.map(([x, y]) => `(${x} ; ${y})`).join(" ")
          : value;
      return unit && unit !== "-" ? `${text} ${unit}` : text;
    },
  },
};
</script>

<style scoped>
.label {
  width: 50%;
}
</style>
