<!-- One submission: what the admin reads, and the two buttons to decide. -->
<template>
  <div>
    <v-btn text small class="mb-2" :to="{ name: 'Admin' }">
      <v-icon left>mdi-arrow-left</v-icon>All the submissions
    </v-btn>
    <v-alert v-if="error" type="error" text>{{ error }}</v-alert>
    <v-alert v-if="isEmailLost" type="warning" text>
      The dataset is rejected, but the email was not sent. Please write to
      {{ submission.uploader_email }}.
    </v-alert>

    <template v-if="submission">
      <v-card outlined class="mb-4">
        <v-card-title>
          Submission {{ submission.id }}
          <submission-status class="ml-3" :status="submission.status" />
        </v-card-title>
        <v-card-text class="text--primary">
          <p>
            Sent on {{ formatDate(submission.created_at) }}
            <template v-if="submission.uploader_email">
              by
              <a :href="`mailto:${submission.uploader_email}`">{{
                submission.uploader_email
              }}</a>
            </template>
          </p>
          <p v-if="submission.reviewed_at">
            Decision of {{ submission.reviewed_by }} on
            {{ formatDate(submission.reviewed_at) }}
          </p>
          <p v-if="submission.rejection_reason" class="reason">
            Reason: {{ submission.rejection_reason }}
          </p>
          <v-alert v-if="submission.status === 'failed'" type="error" text>
            The results could not be calculated. The logs of the server contain
            the error. This dataset cannot be approved.
          </v-alert>
          <v-btn
            v-else
            depressed
            :to="{ name: 'SubmissionTests', params: { id: submission.id } }"
          >
            See the graphs and the results
          </v-btn>
        </v-card-text>
        <v-card-actions v-if="canReject">
          <v-btn
            v-if="submission.status !== 'failed'"
            color="primary"
            depressed
            @click="openDialog('approve')"
          >
            Approve
          </v-btn>
          <v-btn color="error" outlined @click="openDialog('reject')">
            Reject
          </v-btn>
        </v-card-actions>
      </v-card>

      <v-card outlined class="mb-4">
        <v-card-title>Warnings that the uploader accepted</v-card-title>
        <v-card-text class="text--primary">
          <p v-if="!warnings.length">None.</p>
          <ul>
            <li v-for="(warning, index) in warnings" :key="index">
              {{ warning }}
            </li>
          </ul>
        </v-card-text>
      </v-card>

      <v-card outlined class="mb-4">
        <v-card-title>Corrections made on the website</v-card-title>
        <v-card-text class="text--primary">
          <p v-if="!corrections.length">None.</p>
          <ul>
            <li v-for="(correction, index) in corrections" :key="index">
              {{ correction }}
            </li>
          </ul>
        </v-card-text>
      </v-card>

      <v-card outlined class="mb-4">
        <v-card-title>Original files</v-card-title>
        <v-card-text>
          <ul>
            <li v-for="file in submission.files" :key="file.id">
              <a :href="getFileUrl(file)" download>{{ file.original_name }}</a>
              <template v-if="file.sequential_number">
                (specimen {{ file.sequential_number }})
              </template>
            </li>
          </ul>
        </v-card-text>
      </v-card>

      <experiment-specifications :experiment="submission.experiment" />
    </template>
    <div v-else-if="!error" class="text-center pa-8">
      <v-progress-circular indeterminate color="primary" />
    </div>

    <v-dialog v-model="isDialogOpen" max-width="600" :persistent="isSending">
      <v-card>
        <v-card-title>
          {{ decision === "approve" ? "Approve" : "Reject" }} this dataset?
        </v-card-title>
        <v-card-text>
          <p v-if="decision === 'approve'">
            It will be visible on the website immediately.
          </p>
          <v-textarea
            v-else
            v-model="reason"
            label="Reason, sent to the uploader by email"
            :counter="5000"
            autofocus
            outlined
          />
          <v-alert v-if="dialogError" type="error" text>
            {{ dialogError }}
          </v-alert>
        </v-card-text>
        <v-card-actions>
          <v-spacer />
          <v-btn text :disabled="isSending" @click="isDialogOpen = false">
            Cancel
          </v-btn>
          <v-btn
            :color="decision === 'approve' ? 'primary' : 'error'"
            depressed
            :disabled="!canConfirm"
            :loading="isSending"
            @click="confirm"
          >
            {{ decision === "approve" ? "Approve" : "Reject and send" }}
          </v-btn>
        </v-card-actions>
      </v-card>
    </v-dialog>
  </div>
</template>

<script>
import SubmissionStatus from "@/components/admin/SubmissionStatus.vue";
import ExperimentSpecifications from "@/components/ExperimentSpecifications.vue";
import { describeError } from "@/utils/describeError";

export default {
  name: "SubmissionReview",
  components: { ExperimentSpecifications, SubmissionStatus },
  props: {
    submissionId: { type: Number, required: true },
  },
  data() {
    return {
      decision: "approve", // or "reject"
      dialogError: "",
      error: "",
      isDialogOpen: false,
      isEmailLost: false,
      isSending: false,
      reason: "",
      submission: null,
    };
  },
  computed: {
    canReject() {
      return ["waiting for approval", "failed"].includes(
        this.submission.status
      );
    },
    canConfirm() {
      const size = this.reason.trim().length;
      return this.decision === "approve" || (size > 0 && size <= 5000);
    },
    // What the backend understood of each file, in the order of the specimens.
    summaries() {
      return this.submission.check_report?.specimens ?? [];
    },
    warnings() {
      const findings = this.submission.check_report?.findings ?? [];
      return findings
        .filter(({ severity }) => severity === "warning")
        .map(({ location, message }) => {
          const index = this.summaries.findIndex(
            ({ specimen_id: id }) => id === location.specimen_id
          );
          const place = [
            index >= 0 && `Specimen ${index + 1}`,
            location.row_number && `row ${location.row_number}`,
          ].filter(Boolean);
          return place.length ? `${place.join(", ")}: ${message}` : message;
        });
    },
    corrections() {
      return this.submission.corrections.flatMap(
        ({ sequential_number: number, columns, cells }) => [
          ...columns.map(
            (column) =>
              `Specimen ${number}, column '${column.raw_header}': ` +
              this.describeColumn(column)
          ),
          ...cells.map(
            (cell) =>
              `Specimen ${number}, row ${cell.row_number}, column ` +
              `'${this.getHeader(number, cell.column_index)}': ` +
              `'${cell.old_value}' became '${cell.new_value}'`
          ),
        ]
      );
    },
  },
  created() {
    this.load();
  },
  methods: {
    async load() {
      this.error = "";
      try {
        this.submission = await this.$adminApi.getSubmission(this.submissionId);
      } catch (error) {
        this.error = describeError(error);
      }
    },
    openDialog(decision) {
      this.decision = decision;
      this.dialogError = "";
      this.isDialogOpen = true;
    },
    async confirm() {
      this.isSending = true;
      this.dialogError = "";
      try {
        if (this.decision === "approve") {
          await this.$adminApi.approveSubmission(this.submissionId);
        } else {
          const receipt = await this.$adminApi.rejectSubmission(
            this.submissionId,
            { reason: this.reason }
          );
          this.isEmailLost = !receipt.is_email_sent;
        }
        this.isDialogOpen = false;
        await this.load();
      } catch (error) {
        this.dialogError = describeError(error);
      }
      this.isSending = false;
    },
    describeColumn({ status, concept_key: key, unit_symbol: unit }) {
      if (status === "ignored") return "not used";
      return `${key ?? "unknown"} in ${unit ?? "an unknown unit"}`;
    },
    getHeader(number, index) {
      return this.summaries[number - 1]?.columns[index]?.raw_header;
    },
    getFileUrl({ id }) {
      const api = process.env.VUE_APP_API_URL;
      return `${api}admin/submissions/${this.submissionId}/files/${id}`;
    },
    formatDate(date) {
      return date.toLocaleString("fr-CH", {
        dateStyle: "short",
        timeStyle: "short",
      });
    },
  },
};
</script>

<style scoped>
.reason {
  white-space: pre-line;
}
</style>
