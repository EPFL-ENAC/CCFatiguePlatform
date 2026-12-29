<!--
  The page where the user uploads an experiment, in three steps.

  The backend does all the checks. The page sends the answers and shows the problems.
-->
<template>
  <v-container>
    <v-card class="mb-4" outlined>
      <v-card-text class="d-flex align-center flex-wrap">
        <h1 class="text-h6 text--primary mr-4">Data upload</h1>
        <v-spacer />
        <span class="text-caption">{{ saveText }}</span>
        <v-btn
          v-if="isReady && !isIntroOpen && !isOpenElsewhere && !receipt"
          class="ml-4"
          color="primary"
          small
          text
          @click="isIntroOpen = true"
        >
          Instructions
        </v-btn>
      </v-card-text>
    </v-card>

    <v-alert v-if="isOpenElsewhere" type="warning" text>
      This upload is now open in another tab. This tab does not save any more.
      <v-btn class="ml-2" small depressed @click="reload">Continue here</v-btn>
    </v-alert>
    <v-alert v-else-if="receipt" type="success" text>
      <p>
        Thank you! We received your dataset. Its number is
        {{ receipt.submission_id }}.
      </p>
      <p v-if="receipt.has_results">
        An admin will read it before it appears on the website.
      </p>
      <p v-else>
        We could not calculate its results, so an admin will look at the
        problem. You do not need to send it again.
      </p>
      <v-btn small depressed @click="reload">Start a new upload</v-btn>
    </v-alert>
    <upload-intro
      v-else-if="isIntroOpen"
      :has-upload="isReady"
      @start="closeIntro"
    />
    <v-alert v-else-if="startError" type="error" text>
      {{ startError }}
      <v-btn class="ml-2" small depressed @click="start">Try again</v-btn>
    </v-alert>
    <div v-else-if="!isReady" class="text-center pa-8">
      <v-progress-circular indeterminate color="primary" />
    </div>
    <template v-else>
      <v-alert v-if="saveError" type="error" dense text>
        Your last answers are not saved: {{ saveError }}
      </v-alert>
      <v-alert v-if="actionError" type="error" dense text>
        {{ actionError }}
      </v-alert>

      <v-stepper :value="step">
        <v-stepper-header>
          <v-stepper-step
            :step="1"
            :complete="experimentErrors === 0"
            class="step"
            @click="goToStep(1)"
          >
            Experiment
            <small>{{ describeErrors(experimentErrors) }}</small>
          </v-stepper-step>
          <v-divider />
          <v-stepper-step
            :step="2"
            :complete="specimenErrors === 0"
            class="step"
            @click="goToStep(2)"
          >
            {{ isAggregated ? "Data file" : "Specimens and data files" }}
            <small>{{ describeErrors(specimenErrors) }}</small>
          </v-stepper-step>
          <v-divider />
          <v-stepper-step :step="3" class="step" @click="goToStep(3)">
            Review and submit
          </v-stepper-step>
        </v-stepper-header>

        <v-stepper-items>
          <v-stepper-content :step="1">
            <div class="d-flex justify-end mb-2">
              <clear-form-button
                form-ref="experiment"
                target="the experiment form"
              />
            </div>
            <upload-form
              ref="experimentForm"
              form-ref="experiment"
              :fields="vocabulary.experiment_fields"
              :visible-keys="formState.visible_experiment_fields"
              :required-keys="formState.required_experiment_fields"
            />
            <div class="d-flex justify-end mt-4">
              <v-btn color="primary" depressed @click="goToStep(2)">
                Next: {{ isAggregated ? "data file" : "specimens" }}
                <v-icon right>mdi-chevron-right</v-icon>
              </v-btn>
            </div>
          </v-stepper-content>

          <v-stepper-content :step="2">
            <p class="text-body-2">
              <template v-if="isAggregated">
                Send one file with the final values of all the specimens.
              </template>
              <template v-else>
                Add each specimen that you tested, with its form and its data
                file.
              </template>
            </p>
            <specimen-file
              v-if="isAggregated"
              ref="specimenFile"
              :specimen="aggregatedFile"
            />
            <v-row v-else>
              <v-col cols="12" md="4">
                <specimen-list />
              </v-col>
              <v-col cols="12" md="8">
                <v-alert v-if="!selected" type="info" text>
                  Add at least one specimen.
                </v-alert>
                <!-- The key gives a new form to each specimen, with its sections open. -->
                <div v-else :key="selected.id">
                  <specimen-file ref="specimenFile" :specimen="selected" />
                  <div class="d-flex justify-end my-2">
                    <clear-form-button
                      :form-ref="selected.id"
                      target="the form of this specimen"
                    />
                  </div>
                  <upload-form
                    ref="specimenForm"
                    :form-ref="selected.id"
                    :fields="vocabulary.specimen_fields"
                    :visible-keys="formState.visible_specimen_fields"
                    :required-keys="formState.required_specimen_fields"
                  />
                </div>
              </v-col>
            </v-row>
            <div class="d-flex mt-4">
              <v-btn outlined @click="goToStep(1)">
                <v-icon left>mdi-chevron-left</v-icon>
                Back
              </v-btn>
              <v-spacer />
              <v-btn color="primary" depressed @click="goToStep(3)">
                Next: review
                <v-icon right>mdi-chevron-right</v-icon>
              </v-btn>
            </div>
          </v-stepper-content>

          <v-stepper-content :step="3">
            <!-- Created at each visit, so the checks run again. -->
            <review-step v-if="step === 3" @back="goToStep(2)" @edit="edit" />
          </v-stepper-content>
        </v-stepper-items>
      </v-stepper>
    </template>
  </v-container>
</template>

<script>
import ClearFormButton from "@/components/upload/ClearFormButton.vue";
import ReviewStep from "@/components/upload/ReviewStep.vue";
import SpecimenFile from "@/components/upload/SpecimenFile.vue";
import SpecimenList from "@/components/upload/SpecimenList.vue";
import UploadForm from "@/components/upload/UploadForm.vue";
import UploadIntro from "@/components/upload/UploadIntro.vue";
import { hasDraft } from "@/store/upload";
import { mapActions, mapGetters, mapMutations, mapState } from "vuex";

export default {
  name: "DataUpload",
  components: {
    ClearFormButton,
    UploadForm,
    UploadIntro,
    ReviewStep,
    SpecimenFile,
    SpecimenList,
  },
  data() {
    return { step: 1, isIntroOpen: false };
  },
  computed: {
    ...mapState("upload", [
      "actionError",
      "aggregatedFile",
      "formState",
      "isChanging",
      "isOpenElsewhere",
      "receipt",
      "saveCount",
      "selectedId",
      "specimens",
      "startError",
      "vocabulary",
    ]),
    ...mapGetters("upload", [
      "countFindings",
      "isAggregated",
      "isReady",
      "saveError",
      "sentSpecimens",
    ]),
    selected() {
      return this.specimens.find(({ id }) => id === this.selectedId);
    },
    experimentErrors() {
      return this.countFindings("experiment", "error");
    },
    specimenErrors() {
      // Without any specimen, there is one error: add one.
      return this.sentSpecimens.length === 0
        ? 1
        : this.sentSpecimens.reduce(
            (sum, { id }) => sum + this.countFindings(id, "error"),
            0
          );
    },
    saveText() {
      if (this.saveCount > 0 || this.isChanging) return "Saving...";
      if (!this.isReady || this.isOpenElsewhere || this.receipt) return "";
      if (this.saveError) return "";
      return "Saved";
    },
  },
  created() {
    // Only a new user sees the start page. The draft is created after it.
    if (this.isReady || hasDraft()) this.start();
    else this.isIntroOpen = true;
  },
  methods: {
    ...mapActions("upload", ["saveAllForms", "start"]),
    ...mapMutations("upload", ["selectSpecimen", "showAllMessages"]),
    closeIntro() {
      this.isIntroOpen = false;
      this.start();
      window.scrollTo({ top: 0 });
    },
    // Reads the latest answers again, and stops the other tab. After a submission, there
    // is no draft any more: this starts a new one.
    reload() {
      window.location.reload();
    },
    describeErrors(count) {
      return count === 0 ? "Complete" : `${count} remaining`;
    },
    // The user can always go back, but a step must be correct before the next one.
    async goToStep(step) {
      await this.saveAllForms();
      if (step > 1 && this.experimentErrors > 0) return this.showStepErrors(1);
      if (step > 2 && this.specimenErrors > 0) return this.showStepErrors(2);
      // After a failed save, stay here: the message is at the top of the page.
      if (!this.saveError) this.step = step;
      window.scrollTo({ top: 0 });
    },
    async showStepErrors(step) {
      this.step = step;
      const ids = this.sentSpecimens.map(({ id }) => id);
      (step === 1 ? ["experiment"] : ids).forEach(this.showAllMessages);
      if (step === 2) {
        const wrong = ids.find((id) => this.countFindings(id, "error") > 0);
        if (!wrong) return;
        if (!this.isAggregated) this.selectSpecimen(wrong);
      }
      await this.$nextTick();
      if (step === 1) this.$refs.experimentForm.focusFirstError();
      // Aggregated data have no form: the problem is in the file.
      else if (!(await this.$refs.specimenForm?.focusFirstError()))
        this.$refs.specimenFile.showProblems();
    },
    edit(formRef) {
      if (formRef === "experiment") return this.goToStep(1);
      if (!this.isAggregated) this.selectSpecimen(formRef);
      return this.goToStep(2);
    },
  },
};
</script>

<style scoped>
.step {
  cursor: pointer;
}
</style>
