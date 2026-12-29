<!--
  A form of the data upload, in sections that open and close.

  The backend decides which fields exist, which ones to show and what is wrong.
-->
<template>
  <div>
    <finding-alerts :findings="hiddenFieldFindings" />
    <v-expansion-panels :value="openPanels" multiple @change="rememberClosed">
      <v-expansion-panel v-for="section in sections" :key="section.title">
        <v-expansion-panel-header>
          <span class="font-weight-medium">{{ section.title }}</span>
          <v-spacer />
          <v-chip
            v-if="section.errorCount > 0"
            class="flex-grow-0 mr-2"
            :color="section.hasShownError ? 'error' : undefined"
            x-small
            label
          >
            {{ section.errorCount }} remaining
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
              :md="field.value_type === 'point_list' ? 12 : 6"
            >
              <upload-field
                :ref="field.key"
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
  </div>
</template>

<script>
import FindingAlerts from "@/components/upload/FindingAlerts.vue";
import UploadField from "@/components/upload/UploadField.vue";
import { mapActions, mapGetters } from "vuex";

const SECTION_INTROS = {
  General: "Who did the experiment, when, and how the test was run.",
  Publication: "If the work is published.",
  Material: "What was tested.",
  Curing: "How the material was made. Fill in what you know.",
  "Laminates and assemblies": "How the layers and the joints are arranged.",
  Fatigue: "How the fatigue test was loaded, and how it ended.",
  Identification: "Name and date of this specimen.",
  Geometry: "Size of the specimen.",
  Fracture: "Only for the fracture tests.",
  "Test conditions": "Temperature and humidity during the test.",
  DIC: "Only if the strain was measured by digital image correlation.",
};

// Duration of the animation of Vuetify when a section opens.
const OPENING_TIME_MS = 300;

export default {
  name: "UploadForm",
  components: { FindingAlerts, UploadField },
  props: {
    // The name of the form in the store: "experiment" or the id of a specimen.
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
    ...mapGetters("upload", ["getFindings", "getUnitSymbols"]),
    findings() {
      return this.getFindings(this.formRef);
    },
    // For example an answer that no longer applies to this kind of test. The problems of
    // the data file are shown next to the file.
    hiddenFieldFindings() {
      return this.findings.filter(
        ({ location, severity }) =>
          ["experiment", "specimen"].includes(location.scope) &&
          location.field_key !== "data_file" &&
          !this.visibleKeys.includes(location.field_key) &&
          severity !== "info"
      );
    },
    record() {
      return this.$store.state.upload.forms[this.formRef];
    },
    sections() {
      const visible = this.fields.filter(({ key }) =>
        this.visibleKeys.includes(key)
      );
      const titles = [...new Set(visible.map(({ section }) => section))];
      const keysToFix = this.findings
        .filter(({ severity }) => severity === "error")
        .map(({ location }) => location.field_key);
      return titles.map((title) => {
        const fields = visible.filter(({ section }) => section === title);
        const toFix = fields.filter(({ key }) => keysToFix.includes(key));
        return {
          title,
          intro: SECTION_INTROS[title],
          fields,
          firstToFix: toFix[0]?.key,
          errorCount: toFix.length,
          // The label is red only when a message of the section is red too.
          hasShownError: toFix.some(({ key }) =>
            this.getShownFindings(key).some(
              ({ severity }) => severity === "error"
            )
          ),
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
    ...mapActions("upload", ["changeForm", "leaveField"]),
    rememberClosed(openPanels) {
      this.closedTitles = this.sections
        .filter((section, index) => !openPanels.includes(index))
        .map(({ title }) => title);
    },
    // A new form must not be red everywhere: "this field is required" waits until the
    // user leaves the field.
    getShownFindings(key) {
      const { touched, showAll } = this.record;
      return this.findings.filter(
        ({ code, location }) =>
          location.field_key === key &&
          (code !== "FIELD_REQUIRED" || touched[key] || showAll)
      );
    },
    // Takes the user to the first field that has an error. Returns false if there is none.
    async focusFirstError() {
      const section = this.sections.find(({ errorCount }) => errorCount > 0);
      if (!section) return false;
      if (this.closedTitles.includes(section.title)) {
        this.closedTitles = this.closedTitles.filter(
          (title) => title !== section.title
        );
        // The browser cannot go to the field while the section opens.
        await new Promise((resolve) => setTimeout(resolve, OPENING_TIME_MS));
      }
      this.$refs[section.firstToFix][0].focus();
      return true;
    },
  },
};
</script>
