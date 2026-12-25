<!-- The button that empties a form, after a confirmation. -->
<template>
  <v-dialog v-model="isOpen" max-width="440">
    <template #activator="{ on, attrs }">
      <v-btn text small color="grey darken-1" v-bind="attrs" v-on="on">
        <v-icon left small>mdi-restore</v-icon>
        Clear form
      </v-btn>
    </template>
    <v-card>
      <v-card-title>Clear {{ target }}?</v-card-title>
      <v-card-text>
        Everything you typed in {{ target }} will be erased. This cannot be
        undone.
      </v-card-text>
      <v-card-actions>
        <v-spacer />
        <v-btn text @click="isOpen = false">Cancel</v-btn>
        <v-btn color="error" depressed @click="clear">Clear</v-btn>
      </v-card-actions>
    </v-card>
  </v-dialog>
</template>

<script>
export default {
  name: "ClearFormButton",
  props: {
    // The name of the form in the store.
    formRef: { type: String, required: true },
    // The name of the form in the question to the user.
    target: { type: String, required: true },
  },
  data() {
    return { isOpen: false };
  },
  methods: {
    clear() {
      this.isOpen = false;
      this.$store.dispatch("intake/clearForm", this.formRef);
    },
  },
};
</script>
