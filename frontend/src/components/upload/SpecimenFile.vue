<!--
  The data file of one specimen. It is sent to the backend as soon as it is chosen,
  and the backend answers with what it understood.
-->
<template>
  <div class="mb-6">
    <div class="d-flex align-center flex-wrap">
      <v-btn
        :loading="isChanging"
        color="primary"
        outlined
        @click="$refs.fileInput.click()"
      >
        <v-icon left>mdi-file-upload-outline</v-icon>
        {{ specimen.fileName ? "Replace the file" : "Choose the data file *" }}
      </v-btn>
      <span class="ml-3">{{ specimen.fileName }}</span>
      <input
        ref="fileInput"
        :accept="extensions.join()"
        type="file"
        hidden
        @change="sendFile"
      />
    </div>
    <div class="text-caption text--secondary mt-1">
      The measurements of this specimen ({{ extensions.join(", ") }}). The first
      row has the name and the unit of each column, for example Load [kN].
    </div>
    <v-alert v-if="summary" :type="summary.type" class="mt-2" dense text>
      {{ summary.text }}
      <v-btn class="ml-2" small outlined @click="isDialogOpen = true">
        {{ summary.type === "success" ? "See the data" : "Correct the data" }}
      </v-btn>
    </v-alert>
    <finding-alerts class="mt-2" :findings="fileFindings" />
    <data-dialog
      v-model="isDialogOpen"
      :specimen="specimen"
      :file-findings="fileFindings"
    />
  </div>
</template>

<script>
import DataDialog from "@/components/upload/DataDialog.vue";
import FindingAlerts from "@/components/upload/FindingAlerts.vue";
import { mapState } from "vuex";

export default {
  name: "SpecimenFile",
  components: { DataDialog, FindingAlerts },
  props: {
    specimen: { type: Object, required: true },
  },
  data() {
    return { isDialogOpen: false };
  },
  computed: {
    ...mapState("upload", ["forms", "isChanging", "vocabulary"]),
    extensions() {
      return this.vocabulary.file_extensions;
    },
    record() {
      return this.forms[this.specimen.id];
    },
    // What concerns the whole file. A new specimen is not red: "no data file" waits.
    fileFindings() {
      const { findings, touched, showAll } = this.record;
      return findings.filter(
        ({ code, location }) =>
          location.field_key === "data_file" &&
          (code !== "FILE_MISSING" || touched.data_file || showAll)
      );
    },
    // What the backend understood: null without a file, or with a file it cannot read.
    summary() {
      const { row_count: rowCount, columns } = this.record.summary;
      if (columns.length === 0) return null;
      const count = (severity) =>
        this.record.findings.filter(
          (finding) =>
            finding.severity === severity &&
            ["column", "cell"].includes(finding.location.scope)
        ).length;
      const pluralize = this.$options.filters.pluralize;
      const describe = (number, word) => `${number} ${pluralize(word, number)}`;
      const understood = columns.filter(
        ({ status }) => status === "recognized"
      );
      const errors = count("error");
      const warnings = count("warning");
      return {
        type: errors ? "error" : warnings ? "warning" : "success",
        text:
          `${describe(rowCount, "row")}, ${describe(
            columns.length,
            "column"
          )} ` +
          `(${understood.length} understood). In the data: ` +
          `${describe(errors, "error")}, ${describe(warnings, "warning")}.`,
      };
    },
  },
  methods: {
    // Takes the user to the problems of the file.
    showProblems() {
      if (this.summary) this.isDialogOpen = true;
      else this.$el.scrollIntoView({ block: "center" });
    },
    async sendFile(event) {
      const [file] = event.target.files;
      // So that the user can choose the same file again, after a correction.
      event.target.value = "";
      if (!file) return;
      await this.$store.dispatch("upload/saveDataFile", {
        id: this.specimen.id,
        file,
      });
      // The user corrects the problems at once.
      this.isDialogOpen = ["error", "warning"].includes(this.summary?.type);
    },
  },
};
</script>
