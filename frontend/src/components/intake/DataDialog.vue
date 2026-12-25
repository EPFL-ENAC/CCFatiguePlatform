<!-- The window where the user corrects a data file: its columns, then its cells. -->
<template>
  <v-dialog
    :value="value"
    max-width="1100"
    scrollable
    @input="$emit('input', $event)"
  >
    <!-- Start again at the first problem each time that the window opens. -->
    <v-card v-if="value">
      <v-card-title>
        {{ specimen.fileName }}
        <v-spacer />
        <v-btn
          ref="close"
          depressed
          color="primary"
          @click="$emit('input', false)"
        >
          Close
        </v-btn>
      </v-card-title>
      <v-progress-linear :active="isChanging" indeterminate />
      <v-card-text class="text--primary">
        <v-alert v-if="actionError" type="error" dense text>
          {{ actionError }}
        </v-alert>
        <finding-alerts :findings="fileFindings" />
        <h2 class="text-subtitle-1 font-weight-medium">1. The columns</h2>
        <column-table :specimen-id="specimen.id" />
        <v-btn
          v-if="copyCount > 0"
          :disabled="isChanging"
          class="mt-2"
          small
          outlined
          color="primary"
          @click="$store.dispatch('intake/copyColumns', specimen.id)"
        >
          Use my choices for {{ copyCount }} other
          {{ "file" | pluralize(copyCount) }} with the same columns
        </v-btn>
        <h2 class="text-subtitle-1 font-weight-medium mt-6 mb-2">
          2. The cells
        </h2>
        <cell-navigator :specimen-id="specimen.id" />
      </v-card-text>
    </v-card>
  </v-dialog>
</template>

<script>
import CellNavigator from "@/components/intake/CellNavigator.vue";
import ColumnTable from "@/components/intake/ColumnTable.vue";
import FindingAlerts from "@/components/intake/FindingAlerts.vue";
import { mapGetters, mapState } from "vuex";

export default {
  name: "DataDialog",
  components: { CellNavigator, ColumnTable, FindingAlerts },
  props: {
    // Is the window open?
    value: { type: Boolean, required: true },
    specimen: { type: Object, required: true },
    // What concerns the whole file, for example a missing column.
    fileFindings: { type: Array, required: true },
  },
  computed: {
    ...mapState("intake", ["actionError", "isChanging"]),
    ...mapGetters("intake", ["getColumnsToCopy"]),
    // The number of files that can take the same choices.
    copyCount() {
      const copies = this.getColumnsToCopy(this.specimen.id);
      return new Set(copies.map(({ id }) => id)).size;
    },
  },
  watch: {
    // The fields are disabled during a change, so they lose the focus. Without any focus,
    // the Escape key does not close the window.
    async isChanging(isChanging) {
      await this.$nextTick();
      if (!isChanging && document.activeElement === document.body)
        this.$refs.close?.$el.focus({ preventScroll: true });
    },
  },
};
</script>
