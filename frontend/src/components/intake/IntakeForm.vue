<!--
  A form of the data upload, in sections that open and close.

  The backend decides which fields exist, which ones to show and what is wrong.
-->
<template>
  <v-expansion-panels :value="openPanels" multiple @change="rememberClosed">
    <v-expansion-panel v-for="section in sections" :key="section.title">
      <v-expansion-panel-header>
        <span class="font-weight-medium">{{ section.title }}</span>
        <v-spacer />
        <v-chip
          v-if="section.errorCount > 0"
          class="flex-grow-0 mr-2"
          color="error"
          x-small
          label
        >
          {{ section.errorCount }} to fix
        </v-chip>
        <v-chip
          v-else-if="section.hasRequired"
          class="flex-grow-0 mr-2"
          color="success"
          x-small
          label
        >
          done
        </v-chip>
      </v-expansion-panel-header>
      <v-expansion-panel-content eager>
        <p class="text-caption grey--text text--darken-1">
          {{ section.intro }}
        </p>
        <v-row dense>
          <v-col
            v-for="field in section.fields"
            :key="field.key"
            cols="12"
            md="6"
          >
            <intake-field
              :field="field"
              :form="record.form"
              :units="getUnitSymbols(field)"
              :findings="getShownFindings(field.key)"
              :is-required="requiredKeys.includes(field.key)"
              @change="
                (changes, immediate) =>
                  changeForm({ formRef, changes, immediate })
              "
              @leave="leaveField({ formRef, key: field.key })"
            />
          </v-col>
        </v-row>
      </v-expansion-panel-content>
    </v-expansion-panel>
  </v-expansion-panels>
</template>

<script>
import IntakeField from "@/components/intake/IntakeField.vue";
import { mapActions, mapGetters } from "vuex";

const SECTION_INTROS = {
  General: "Who did the experiment, when, and how the test was run.",
  Publication: "If the work is published.",
  Material: "What was tested.",
  Curing: "How the material was made. Fill in what you know.",
  "Laminates and assemblies": "How the layers and the joints are arranged.",
  Fatigue: "How the fatigue test was loaded.",
};

export default {
  name: "IntakeForm",
  components: { IntakeField },
  props: {
    // The name of the form in the store.
    formRef: { type: String, required: true },
    fields: { type: Array, required: true },
    visibleKeys: { type: Array, required: true },
    requiredKeys: { type: Array, required: true },
  },
  data() {
    // All the sections start open, so that nobody misses one.
    return { closedTitles: [] };
  },
  computed: {
    ...mapGetters("intake", ["getUnitSymbols"]),
    record() {
      return this.$store.state.intake.forms[this.formRef];
    },
    sections() {
      const visible = this.fields.filter(({ key }) =>
        this.visibleKeys.includes(key)
      );
      const titles = [...new Set(visible.map(({ section }) => section))];
      const keysToFix = this.record.findings
        .filter(({ severity }) => severity === "error")
        .map(({ location }) => location.field_key);
      return titles.map((title) => {
        const fields = visible.filter(({ section }) => section === title);
        return {
          title,
          intro: SECTION_INTROS[title],
          fields,
          errorCount: fields.filter(({ key }) => keysToFix.includes(key))
            .length,
          hasRequired: fields.some(({ key }) =>
            this.requiredKeys.includes(key)
          ),
        };
      });
    },
    // Vuetify wants the positions, but they change when a section appears.
    openPanels() {
      return [...this.sections.keys()].filter(
        (index) => !this.closedTitles.includes(this.sections[index].title)
      );
    },
  },
  methods: {
    ...mapActions("intake", ["changeForm", "leaveField"]),
    rememberClosed(openPanels) {
      this.closedTitles = this.sections
        .filter((section, index) => !openPanels.includes(index))
        .map(({ title }) => title);
    },
    // A new form must not be red everywhere: "this field is required" waits until the
    // user leaves the field.
    getShownFindings(key) {
      const { findings, touched, showAll } = this.record;
      return findings.filter(
        ({ code, location }) =>
          location.field_key === key &&
          (code !== "FIELD_REQUIRED" || touched[key] || showAll)
      );
    },
  },
};
</script>
