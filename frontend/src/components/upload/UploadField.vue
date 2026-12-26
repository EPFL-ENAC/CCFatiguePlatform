<!--
  One field of the upload forms: a text, a number, a choice, a date or a list of points.

  The backend describes the field and checks the answer. This component only shows
  them, and tells the form what the user does.
-->
<template>
  <div>
    <v-row dense>
      <v-col>
        <v-select
          v-if="options"
          :value="value"
          :items="options"
          item-text="label"
          v-bind="commonProps"
          clearable
          @change="changeValue($event, true)"
          @blur="$emit('leave')"
        />
        <v-text-field
          v-else-if="isDate"
          ref="dateInput"
          :value="value"
          :placeholder="placeholder"
          v-bind="commonProps"
          inputmode="numeric"
          persistent-placeholder
          @input="typeDate"
          @blur="$emit('leave')"
        >
          <template #append>
            <v-menu
              v-model="isCalendarOpen"
              :close-on-content-click="false"
              min-width="auto"
              left
              offset-y
            >
              <template #activator="{ on, attrs }">
                <v-icon aria-label="Open the calendar" v-bind="attrs" v-on="on">
                  mdi-calendar
                </v-icon>
              </template>
              <v-date-picker
                :value="calendarValue"
                :type="field.value_type === 'date' ? 'date' : 'month'"
                no-title
                @input="pickDate"
              />
            </v-menu>
          </template>
        </v-text-field>
        <point-list
          v-else-if="field.value_type === 'point_list'"
          :points="form.points"
          v-bind="commonProps"
          @change="$emit('change', { points: $event })"
          @leave="$emit('leave')"
        />
        <v-text-field
          v-else
          :value="value"
          v-bind="commonProps"
          :inputmode="field.value_type === 'text' ? 'text' : 'decimal'"
          @input="changeValue($event)"
          @blur="$emit('leave')"
        />
      </v-col>
      <v-col v-if="units.length > 0" cols="4">
        <v-select
          :value="chosenUnit"
          :items="units"
          :disabled="units.length === 1"
          label="Unit"
          hide-details
          dense
          outlined
          @change="$emit('change', { units: { [field.key]: $event } }, true)"
        />
      </v-col>
    </v-row>
    <div
      v-for="message in getMessages('warning')"
      :key="message"
      class="text-caption orange--text text--darken-3 mb-2"
    >
      <v-icon small color="orange darken-3">mdi-alert</v-icon>
      {{ message }}
    </div>
  </div>
</template>

<script>
import PointList from "@/components/upload/PointList.vue";
import {
  dateFromApi,
  dateToApi,
  DATE_PLACEHOLDER,
  formatDateTyping,
} from "@/utils/upload/dates.js";
import { getChosenUnit } from "@/utils/upload/formAnswers.js";

const YES_NO = [
  { value: "yes", label: "Yes" },
  { value: "no", label: "No" },
];

export default {
  name: "UploadField",
  components: { PointList },
  props: {
    field: { type: Object, required: true },
    form: { type: Object, required: true },
    units: { type: Array, required: true },
    findings: { type: Array, required: true },
    isRequired: { type: Boolean, required: true },
  },
  data() {
    return { isCalendarOpen: false };
  },
  computed: {
    value() {
      return this.form.values[this.field.key] ?? "";
    },
    chosenUnit() {
      return getChosenUnit(this.form, this.field, this.units);
    },
    options() {
      return this.field.value_type === "boolean" ? YES_NO : this.field.options;
    },
    placeholder() {
      return DATE_PLACEHOLDER[this.field.value_type];
    },
    isDate() {
      return this.placeholder !== undefined;
    },
    // The calendar only accepts a complete date.
    calendarValue() {
      const date = dateToApi(this.value);
      return date !== this.value && Date.parse(date) ? date : undefined;
    },
    commonProps() {
      return {
        label: this.field.label + (this.isRequired ? " *" : ""),
        hint: this.field.help_text,
        errorMessages: this.getMessages("error"),
        persistentHint: true,
        dense: true,
        outlined: true,
      };
    },
  },
  methods: {
    getMessages(severity) {
      return this.findings
        .filter((finding) => finding.severity === severity)
        .map(({ message, suggestion }) =>
          suggestion ? `${message} ${suggestion}` : message
        );
    },
    changeValue(value, immediate = false) {
      this.$emit("change", { values: { [this.field.key]: value } }, immediate);
    },
    typeDate(text) {
      const date = formatDateTyping(text, this.field.value_type);
      this.changeValue(date);
      // When we remove a letter, the date does not change and Vuetify keeps the letter.
      this.$nextTick(() => {
        this.$refs.dateInput.lazyValue = date;
      });
    },
    focus() {
      this.$el.scrollIntoView({ block: "center" });
      this.$el.querySelector("input")?.focus();
    },
    pickDate(date) {
      this.isCalendarOpen = false;
      this.changeValue(dateFromApi(date), true);
    },
  },
};
</script>
