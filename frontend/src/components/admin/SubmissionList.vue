<!-- All the submissions, those waiting for approval first. A click opens one. -->
<template>
  <v-card outlined>
    <v-card-title>Submissions</v-card-title>
    <v-alert v-if="error" type="error" text>{{ error }}</v-alert>
    <v-data-table
      v-else
      :headers="headers"
      :items="submissions"
      :loading="isLoading"
      class="submissions"
      @click:row="open"
    >
      <template #[`item.status`]="{ value }">
        <submission-status :status="value" />
      </template>
      <template #[`item.created_at`]="{ value }">
        {{ value.toLocaleDateString("fr-CH") }}
      </template>
      <template #no-data>There is no submission.</template>
    </v-data-table>
  </v-card>
</template>

<script>
import SubmissionStatus from "@/components/admin/SubmissionStatus.vue";
import { describeError } from "@/utils/describeError";

export default {
  name: "SubmissionList",
  components: { SubmissionStatus },
  data() {
    return {
      error: "",
      headers: [
        { text: "Number", value: "id" },
        { text: "Status", value: "status" },
        { text: "Researcher", value: "researcher" },
        { text: "Laboratory", value: "laboratory" },
        { text: "Type of test", value: "experiment_type" },
        { text: "Date", value: "created_at" },
      ],
      isLoading: true,
      submissions: [],
    };
  },
  async created() {
    try {
      this.submissions = await this.$adminApi.getSubmissions();
    } catch (error) {
      this.error = describeError(error);
    }
    this.isLoading = false;
  },
  methods: {
    open({ id }) {
      this.$router.push({ name: "SubmissionReview", params: { id } });
    },
  },
};
</script>

<style scoped>
.submissions :deep(tbody tr) {
  cursor: pointer;
}
</style>
