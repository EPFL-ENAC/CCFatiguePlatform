<!-- What we will keep from the data file of one specimen, to read before the submission. -->
<template>
  <div class="mt-4">
    <div class="text-subtitle-2">Data file</div>
    <p class="mb-1">
      {{ specimen.fileName }}: {{ summary.row_count }}
      {{ "row" | pluralize(summary.row_count) }},
      {{ specimen.cellEdits.length }}
      {{ "cell" | pluralize(specimen.cellEdits.length) }} corrected
    </p>
    <v-simple-table dense>
      <thead>
        <tr>
          <th>Column in the file</th>
          <th>Meaning</th>
          <th>Unit</th>
          <th>Stored in</th>
        </tr>
      </thead>
      <tbody>
        <tr v-for="column in summary.columns" :key="column.column_index">
          <td>{{ column.raw_header }}</td>
          <template v-if="column.status === 'recognized'">
            <td>{{ getLabel(column.concept_key) }}</td>
            <td>{{ column.unit_symbol }}</td>
            <td>{{ column.canonical_unit_symbol }}</td>
          </template>
          <td v-else colspan="3" class="text--secondary">Not used</td>
        </tr>
      </tbody>
    </v-simple-table>
  </div>
</template>

<script>
export default {
  name: "ReviewFile",
  props: {
    specimen: { type: Object, required: true },
  },
  computed: {
    summary() {
      return this.$store.state.upload.forms[this.specimen.id].summary;
    },
  },
  methods: {
    getLabel(key) {
      const meanings = this.$store.getters["upload/getMeanings"];
      return meanings(this.specimen.id).find((column) => column.key === key)
        .label;
    },
  },
};
</script>
