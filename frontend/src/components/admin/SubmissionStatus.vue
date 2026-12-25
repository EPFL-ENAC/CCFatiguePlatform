<!-- The status of a submission, with a color. -->
<template>
  <v-chip small :color="color" :outlined="!color">{{ status }}</v-chip>
</template>

<script>
const COLORS = {
  "waiting for approval": "amber lighten-3",
  failed: "red lighten-4",
  approved: "green lighten-4",
};

export default {
  name: "SubmissionStatus",
  props: {
    status: { type: String, required: true },
  },
  computed: {
    color() {
      return COLORS[this.status];
    },
  },
};
</script>
