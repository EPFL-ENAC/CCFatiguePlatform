<!--
  The new data upload page. It will replace DataUpload.vue when it is complete.

  The backend does all the checks. The page sends the answers and shows the problems.
-->
<template>
  <v-container>
    <v-card class="mb-4" outlined>
      <v-card-text class="d-flex align-center flex-wrap">
        <h1 class="text-h6 text--primary mr-4">Data upload</h1>
        <template v-if="isReady">
          <v-chip
            :color="errorCount > 0 ? 'error' : 'success'"
            class="mr-2"
            small
          >
            {{ errorCount }} {{ "error" | pluralize(errorCount) }}
          </v-chip>
          <v-chip :color="warningCount > 0 ? 'warning' : undefined" small>
            {{ warningCount }} {{ "warning" | pluralize(warningCount) }}
          </v-chip>
        </template>
        <v-spacer />
        <span class="text-caption">{{ saveText }}</span>
      </v-card-text>
    </v-card>

    <v-alert v-if="startError" type="error" text>
      {{ startError }}
      <v-btn class="ml-2" small depressed @click="start">Try again</v-btn>
    </v-alert>
    <div v-else-if="!isReady" class="text-center pa-8">
      <v-progress-circular indeterminate color="primary" />
    </div>
    <template v-else>
      <v-alert v-if="saveStatus === 'error'" type="error" dense text>
        Your last answers are not saved: {{ saveError }}
      </v-alert>
      <p class="text-body-2">
        Tell us about the experiment. The fields marked * are required.
      </p>
      <intake-form
        form-ref="experiment"
        :fields="vocabulary.experiment_fields"
        :visible-keys="formState.visible_experiment_fields"
        :required-keys="formState.required_experiment_fields"
      />
      <clear-form-button
        class="mt-4"
        form-ref="experiment"
        target="the experiment form"
      />
    </template>
  </v-container>
</template>

<script>
import ClearFormButton from "@/components/intake/ClearFormButton.vue";
import IntakeForm from "@/components/intake/IntakeForm.vue";
import { mapActions, mapGetters, mapState } from "vuex";

export default {
  name: "NewDataUpload",
  components: { ClearFormButton, IntakeForm },
  computed: {
    ...mapState("intake", [
      "forms",
      "formState",
      "saveError",
      "saveStatus",
      "startError",
      "vocabulary",
    ]),
    ...mapGetters("intake", ["isReady"]),
    errorCount() {
      return this.countFindings("error");
    },
    warningCount() {
      return this.countFindings("warning");
    },
    saveText() {
      if (this.saveStatus === "saving") return "Saving...";
      if (this.saveStatus === "saved")
        return "Saved. You can continue later in this browser, within 30 days.";
      return "";
    },
  },
  created() {
    this.start();
  },
  methods: {
    ...mapActions("intake", ["start"]),
    countFindings(severity) {
      return this.forms.experiment.findings.filter(
        (finding) => finding.severity === severity
      ).length;
    },
  },
};
</script>
