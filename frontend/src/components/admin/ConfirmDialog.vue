<!-- A question before an action. The window stays open if the backend refuses. -->
<template>
  <v-dialog v-model="isOpen" max-width="600" :persistent="isRunning">
    <v-card>
      <v-card-title>{{ title }}</v-card-title>
      <v-card-text>
        <slot />
        <v-alert v-if="error" class="mt-4" type="error" text>{{
          error
        }}</v-alert>
      </v-card-text>
      <v-card-actions>
        <v-spacer />
        <v-btn text :disabled="isRunning" @click="isOpen = false">Cancel</v-btn>
        <v-btn
          :color="color"
          depressed
          :disabled="disabled"
          :loading="isRunning"
          @click="confirm"
        >
          {{ label }}
        </v-btn>
      </v-card-actions>
    </v-card>
  </v-dialog>
</template>

<script>
import { describeError } from "@/utils/describeError";

export default {
  name: "ConfirmDialog",
  props: {
    title: { type: String, required: true },
    // The text of the button.
    label: { type: String, required: true },
    // An async function, that runs after the confirmation.
    action: { type: Function, required: true },
    color: { type: String, default: "error" },
    disabled: { type: Boolean, default: false },
  },
  data() {
    return { error: "", isOpen: false, isRunning: false };
  },
  methods: {
    // Called by the parent.
    open() {
      this.error = "";
      this.isOpen = true;
    },
    async confirm() {
      this.error = "";
      this.isRunning = true;
      try {
        await this.action();
        this.isOpen = false;
      } catch (error) {
        this.error = describeError(error);
      }
      this.isRunning = false;
    },
  },
};
</script>
