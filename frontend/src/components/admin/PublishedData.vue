<!-- The published and hidden experiments, and what an admin can do with them. -->
<template>
  <v-card outlined>
    <v-card-title>
      Published data
      <v-spacer />
      <v-btn small outlined @click="$refs.recalculateAll.open()">
        Recalculate all
      </v-btn>
    </v-card-title>
    <v-alert v-if="error" type="error" text>{{ error }}</v-alert>
    <v-alert v-if="message" type="info" text>{{ message }}</v-alert>
    <v-data-table
      :headers="headers"
      :items="experiments"
      :loading="isLoading || busyId !== null"
    >
      <template #[`item.is_hidden`]="{ value }">
        <v-chip small :color="value ? '' : 'green lighten-4'" :outlined="value">
          {{ value ? "hidden" : "published" }}
        </v-chip>
      </template>
      <template #[`item.calculated_at`]="{ item, value }">
        <template v-if="isAggregated(item)">Aggregated data</template>
        <template v-else>{{ value ? formatDate(value) : "–" }}</template>
      </template>
      <template #[`item.actions`]="{ item }">
        <div class="actions">
          <v-btn small text :to="getReviewPage(item)">See</v-btn>
          <v-btn small text :disabled="busyId !== null" @click="toggle(item)">
            {{ item.is_hidden ? "Show again" : "Hide" }}
          </v-btn>
          <!-- Aggregated data are already results. -->
          <v-btn
            v-if="!isAggregated(item)"
            small
            text
            :disabled="busyId !== null"
            :loading="busyId === item.id"
            @click="recalculate(item)"
          >
            Recalculate
          </v-btn>
          <v-btn small text color="error" @click="askToDelete(item)">
            Delete
          </v-btn>
        </div>
      </template>
      <template #no-data>There is no experiment.</template>
    </v-data-table>

    <confirm-dialog
      ref="recalculateAll"
      title="Recalculate all the experiments?"
      label="Recalculate all"
      color="primary"
      :action="recalculateAll"
    >
      The new results replace the old ones. It can take several minutes.
    </confirm-dialog>
    <confirm-dialog
      ref="delete"
      title="Delete this experiment?"
      label="Delete permanently"
      :action="deleteExperiment"
    >
      The experiment {{ toDelete.id }} of {{ toDelete.researcher }} will be
      deleted with its specimens, its results and its files. This cannot be
      undone. To remove it only from the website, use "Hide".
    </confirm-dialog>
  </v-card>
</template>

<script>
import ConfirmDialog from "@/components/admin/ConfirmDialog.vue";
import { describeError } from "@/utils/describeError";
import { formatDate } from "@/utils/formatDate";

export default {
  name: "PublishedData",
  components: { ConfirmDialog },
  data() {
    return {
      busyId: null, // the experiment that is changing
      error: "",
      experiments: [],
      headers: [
        { text: "Number", value: "id" },
        { text: "Status", value: "is_hidden" },
        { text: "Researcher", value: "researcher" },
        { text: "Laboratory", value: "laboratory" },
        { text: "Type of test", value: "experiment_type" },
        { text: "Results calculated on", value: "calculated_at" },
        { text: "", value: "actions", sortable: false },
      ],
      isLoading: true,
      message: "",
      toDelete: {},
    };
  },
  created() {
    this.load();
  },
  methods: {
    async load() {
      try {
        this.experiments = await this.$adminApi.getManagedExperiments();
      } catch (error) {
        this.error = describeError(error);
      }
      this.isLoading = false;
    },
    // Runs an action on one experiment, then reads the list again.
    async run({ id }, action) {
      this.error = "";
      this.message = "";
      this.busyId = id;
      try {
        await action(id);
        await this.load();
      } catch (error) {
        this.error = describeError(error);
      }
      this.busyId = null;
    },
    toggle(experiment) {
      return this.run(experiment, (id) =>
        experiment.is_hidden
          ? this.$adminApi.showExperiment(id)
          : this.$adminApi.hideExperiment(id)
      );
    },
    recalculate(experiment) {
      return this.run(experiment, async (id) => {
        await this.$adminApi.recalculateExperiment(id);
        this.message = `The results of the experiment ${id} are new.`;
      });
    },
    async recalculateAll() {
      this.error = "";
      this.message = "";
      const { failed_ids: failed } =
        await this.$adminApi.recalculateAllExperiments();
      if (failed.length) {
        this.error =
          "These experiments keep their old results, because the calculation " +
          `failed: ${failed.join(
            ", "
          )}. The logs of the server contain the errors.`;
      } else this.message = "All the results are new.";
      await this.load();
    },
    askToDelete(experiment) {
      this.toDelete = experiment;
      this.$refs.delete.open();
    },
    async deleteExperiment() {
      await this.$adminApi.deleteExperiment(this.toDelete.id);
      await this.load();
    },
    isAggregated({ data_level: level }) {
      return level === "aggregated";
    },
    getReviewPage({ submission_id: id }) {
      return { name: "SubmissionReview", params: { id } };
    },
    formatDate,
  },
};
</script>

<style scoped>
.actions {
  white-space: nowrap;
}
</style>
