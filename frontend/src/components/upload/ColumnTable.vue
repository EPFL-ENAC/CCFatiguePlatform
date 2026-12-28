<!--
  What the backend understood of each column of a data file. The user can correct the
  meaning and the unit, or say that the column is not used.
-->
<template>
  <v-simple-table dense>
    <thead>
      <tr>
        <th>Column in the file</th>
        <th>Meaning</th>
        <th>Unit</th>
        <th></th>
      </tr>
    </thead>
    <tbody>
      <tr v-for="column in items" :key="column.column_index">
        <td>{{ column.column_index + 1 }}. {{ column.raw_header }}</td>
        <td class="meaning">
          <v-select
            :value="column.meaning"
            :items="meanings"
            :disabled="isChanging"
            :error="column.hasError"
            placeholder="Choose"
            item-value="key"
            item-text="label"
            hide-details
            dense
            @change="chooseMeaning(column, $event)"
          />
        </td>
        <td class="unit">
          <v-select
            v-if="column.units.length > 0"
            :value="column.unit_symbol"
            :items="column.units"
            :disabled="isChanging"
            :error="column.hasError"
            placeholder="Choose"
            hide-details
            dense
            @change="
              correct(column, { concept_key: column.meaning, unit: $event })
            "
          />
        </td>
        <td class="text-caption">
          <div
            v-for="{ message, severity, suggestion } in column.findings"
            :key="message"
            :class="severity === 'info' ? '' : `${severity}--text`"
          >
            {{ message }} {{ suggestion }}
          </div>
          <v-btn
            v-if="column.source === 'user'"
            :disabled="isChanging"
            x-small
            text
            color="primary"
            @click="correct(column, {})"
          >
            Undo my choice
          </v-btn>
        </td>
      </tr>
    </tbody>
  </v-simple-table>
</template>

<script>
import { mapGetters, mapState } from "vuex";

const NOT_USED = "not used";

export default {
  name: "ColumnTable",
  props: {
    specimenId: { type: String, required: true },
  },
  computed: {
    ...mapState("upload", ["forms", "isChanging", "vocabulary"]),
    ...mapGetters("upload", ["getMeanings"]),
    meanings() {
      return [
        { key: NOT_USED, label: "Not used" },
        ...this.getMeanings(this.specimenId),
      ];
    },
    items() {
      const { findings, summary } = this.forms[this.specimenId];
      return summary.columns.map((column) => {
        const ownFindings = findings.filter(
          ({ location }) =>
            location.scope === "column" &&
            location.column_index === column.column_index
        );
        const isUsed = column.status !== "ignored";
        return {
          ...column,
          meaning: isUsed ? column.concept_key : NOT_USED,
          units: isUsed ? this.getUnits(column.concept_key) : [],
          findings: ownFindings,
          hasError: ownFindings.some(({ severity }) => severity === "error"),
        };
      });
    },
  },
  methods: {
    getUnits(key) {
      const meaning = this.meanings.find((item) => item.key === key);
      const units =
        this.vocabulary.units_by_dimension[meaning?.dimension] ?? [];
      return units.map(({ symbol }) => ({
        value: symbol,
        text: symbol === "-" ? "no unit" : symbol,
      }));
    },
    chooseMeaning(column, key) {
      this.correct(
        column,
        key === NOT_USED ? { is_ignored: true } : { concept_key: key }
      );
    },
    correct(column, override) {
      this.$store.dispatch("upload/correctColumn", {
        id: this.specimenId,
        columnIndex: column.column_index,
        override,
      });
    },
  },
};
</script>

<style scoped>
.meaning {
  min-width: 200px;
}
.unit {
  min-width: 110px;
}
</style>
