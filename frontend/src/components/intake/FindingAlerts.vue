<!-- A list of problems that do not belong to a field, a column or a cell. -->
<template>
  <div>
    <v-alert
      v-for="{ message, severity, suggestion } in findings"
      :key="message"
      :type="severity"
      dense
      text
    >
      {{ message }} {{ suggestion }}
    </v-alert>
  </div>
</template>

<script>
export default {
  name: "FindingAlerts",
  props: {
    findings: { type: Array, required: true },
  },
};
</script>
