<!--
  The last step: everything that the user will submit. Nothing is corrected here.

  The backend runs all the checks again, and decides if the upload can be submitted.
-->
<template>
  <div>
    <v-progress-linear v-if="isChecking" indeterminate class="mb-4" />
    <v-alert v-else-if="!report" type="error" text>
      The checks did not run.
      <v-btn class="ml-2" small depressed @click="check">Try again</v-btn>
    </v-alert>
    <template v-else>
      <v-alert v-if="report.can_submit" type="success" text>
        There is no error. Read this summary before you submit.
      </v-alert>
      <finding-alerts v-else :findings="errors" />
    </template>

    <v-expansion-panels v-model="openPanels" multiple>
      <v-expansion-panel v-for="item in items" :key="item.formRef">
        <v-expansion-panel-header>
          <span class="font-weight-medium">{{ item.title }}</span>
          <v-spacer />
          <v-chip
            v-if="item.warnings.length > 0"
            class="flex-grow-0 mr-2"
            color="warning"
            x-small
            label
          >
            {{ item.warnings.length }}
            {{ "warning" | pluralize(item.warnings.length) }}
          </v-chip>
        </v-expansion-panel-header>
        <v-expansion-panel-content>
          <div
            v-for="{ text, count } in groupMessages(item.warnings)"
            :key="text"
            class="text-body-2 orange--text text--darken-3"
          >
            <v-icon small color="orange darken-3">mdi-alert</v-icon>
            {{ text }}
            <template v-if="count > 1">
              (and {{ count - 1 }} {{ "other" | pluralize(count - 1) }})
            </template>
          </div>
          <review-answers
            :form-ref="item.formRef"
            :fields="item.fields"
            :visible-keys="item.visibleKeys"
          />
          <review-file v-if="item.specimen" :specimen="item.specimen" />
          <v-btn
            class="mt-4"
            small
            outlined
            color="primary"
            @click="$emit('edit', item.formRef)"
          >
            <v-icon left small>mdi-pencil</v-icon>
            Edit
          </v-btn>
        </v-expansion-panel-content>
      </v-expansion-panel>
    </v-expansion-panels>

    <p class="mt-4 mb-0 text-body-2">
      After you submit, you can no longer change this upload.
    </p>
    <div class="d-flex mt-4">
      <v-btn :disabled="isChanging" outlined @click="$emit('back')">
        <v-icon left>mdi-chevron-left</v-icon>
        Back
      </v-btn>
      <v-spacer />
      <v-btn
        :disabled="!report || !report.can_submit"
        :loading="isChanging"
        color="primary"
        depressed
        @click="submit"
      >
        <v-icon left>mdi-send</v-icon>
        Submit
      </v-btn>
    </div>
  </div>
</template>

<script>
import FindingAlerts from "@/components/upload/FindingAlerts.vue";
import ReviewAnswers from "@/components/upload/ReviewAnswers.vue";
import ReviewFile from "@/components/upload/ReviewFile.vue";
import { mapGetters, mapState } from "vuex";

export default {
  name: "ReviewStep",
  components: { FindingAlerts, ReviewAnswers, ReviewFile },
  data() {
    return {
      report: null,
      isChecking: false,
      // All the panels start open, so that the user reads everything.
      openPanels: [],
    };
  },
  computed: {
    ...mapState("upload", ["forms", "formState", "isChanging", "vocabulary"]),
    ...mapGetters("upload", ["getFindings", "isAggregated", "sentSpecimens"]),
    items() {
      return [
        {
          formRef: "experiment",
          title: "Experiment",
          fields: this.vocabulary.experiment_fields,
          visibleKeys: this.formState.visible_experiment_fields,
          warnings: this.getWarnings("experiment"),
        },
        ...this.sentSpecimens.map((specimen, index) => ({
          formRef: specimen.id,
          title: this.isAggregated
            ? "Aggregated data"
            : `Specimen ${index + 1}: ${
                this.forms[specimen.id].form.values.specimen_name
              }`,
          // Aggregated data have no form.
          fields: this.isAggregated ? [] : this.vocabulary.specimen_fields,
          visibleKeys: this.formState.visible_specimen_fields,
          warnings: this.getWarnings(specimen.id),
          specimen,
        })),
      ];
    },
    errors() {
      return this.report.findings.filter(
        ({ severity }) => severity === "error"
      );
    },
  },
  created() {
    this.openPanels = [...this.items.keys()];
    this.check();
  },
  methods: {
    async check() {
      this.isChecking = true;
      this.report = await this.$store.dispatch("upload/checkDraft");
      this.isChecking = false;
    },
    async submit() {
      await this.$store.dispatch("upload/submitDraft");
      // The page shows the answer at the top.
      window.scrollTo({ top: 0 });
    },
    getWarnings(formRef) {
      return this.getFindings(formRef).filter(
        ({ severity }) => severity === "warning"
      );
    },
    // The same problem can concern 200 cells: show the first message and the number.
    groupMessages(warnings) {
      const groups = {};
      for (const { code, location, message } of warnings) {
        const place =
          location.scope === "cell" ? location.column_index : message;
        const key = `${code} ${place}`;
        const row = location.row_number ? `Row ${location.row_number}: ` : "";
        groups[key] = groups[key] ?? { text: row + message, count: 0 };
        groups[key].count++;
      }
      return Object.values(groups);
    },
  },
};
</script>
