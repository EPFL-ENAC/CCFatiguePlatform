<!-- The start page of the data upload: what it is for, how it works, what to prepare. -->
<template>
  <v-card class="pa-4" outlined>
    <v-card-text class="text-body-1 text--primary">
      <h2 class="text-h5 mb-2">Share your test data</h2>
      <p>Add your fatigue or quasi-static tests to the CCFatigue database.</p>

      <h3 class="text-h6 mt-6 mb-2">How it works</h3>
      <v-row>
        <v-col
          v-for="(step, index) in steps"
          :key="step.title"
          cols="12"
          md="4"
        >
          <div class="d-flex">
            <v-avatar class="mr-3 white--text" color="primary" size="32">
              {{ index + 1 }}
            </v-avatar>
            <div>
              <div class="font-weight-medium">{{ step.title }}</div>
              <div class="text-body-2">{{ step.text }}</div>
            </div>
          </div>
        </v-col>
      </v-row>

      <h3 class="text-h6 mt-6 mb-2">What to prepare</h3>
      <v-row>
        <v-col v-for="item in items" :key="item.title" cols="12" md="4">
          <div class="d-flex">
            <v-icon class="mr-3 align-self-start" color="primary" size="32">
              {{ item.icon }}
            </v-icon>
            <div>
              <div class="font-weight-medium">{{ item.title }}</div>
              <div class="text-body-2">{{ item.text }}</div>
            </div>
          </div>
        </v-col>
      </v-row>
    </v-card-text>
    <v-card-actions class="px-4">
      <v-btn color="primary" depressed @click="$emit('start')">
        {{ hasUpload ? "Continue my upload" : "Start an upload" }}
        <v-icon right>mdi-chevron-right</v-icon>
      </v-btn>
    </v-card-actions>
  </v-card>
</template>

<script>
export default {
  name: "UploadIntro",
  props: {
    // The user already started, and reads the instructions again.
    hasUpload: { type: Boolean, required: true },
  },
  created() {
    this.steps = [
      {
        title: "Describe the experiment",
        text: "The laboratory, the material and the test conditions.",
      },
      {
        title: "Add your data files",
        text: "The measurements of your specimens, or aggregated data.",
      },
      { title: "Review and submit" },
    ];
    this.items = [
      {
        icon: "mdi-file-document-outline",
        title: "The description of your tests",
        text: "The material, the size of the specimens and the test conditions.",
      },
      {
        icon: "mdi-file-multiple-outline",
        title: "Your measurements",
        text: "One file for each specimen, for example with the load, the displacement and the cycles.",
      },
      {
        icon: "mdi-file-table-outline",
        title: "Or aggregated data",
      },
    ];
  },
};
</script>
