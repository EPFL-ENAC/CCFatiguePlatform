<!--
  The wrong cells of a data file, one after the other, with the rows around them.

  A file can have 500,000 rows, so we only ask the backend for the rows to show.
-->
<template>
  <div>
    <div v-if="edits.length > 0" class="mb-2">
      {{ edits.length }} {{ "cell" | pluralize(edits.length) }} corrected (in
      blue). Your file does not change.
      <v-btn :disabled="isChanging" small text color="primary" @click="undoAll">
        Undo all the corrections
      </v-btn>
    </div>

    <template v-if="current">
      <div class="d-flex align-center mb-2">
        <v-btn
          :disabled="isChanging || cells.length === 1"
          small
          outlined
          @click="move(-1)"
        >
          <v-icon left small>mdi-chevron-left</v-icon>
          Previous
        </v-btn>
        <span class="mx-4">
          <strong>Cell {{ index + 1 }} of {{ cells.length }}</strong>
          (row {{ current.row }}, column {{ current.column + 1 }})
        </span>
        <v-btn
          :disabled="isChanging || cells.length === 1"
          small
          outlined
          @click="move(1)"
        >
          Next
          <v-icon right small>mdi-chevron-right</v-icon>
        </v-btn>
      </div>
      <finding-alerts :findings="current.findings" />
      <p class="text-caption mb-1">
        Write the right value and press Enter. You can change any cell.
      </p>
      <div class="table-area">
        <table>
          <thead>
            <tr>
              <th>1</th>
              <th v-for="(header, column) in headers" :key="column">
                {{ header }}
              </th>
            </tr>
          </thead>
          <tbody>
            <tr v-for="{ row_number: row, cells: values } in rows" :key="row">
              <th>{{ row }}</th>
              <td v-for="(value, column) in values" :key="column">
                <input
                  :ref="getKey(row, column)"
                  :value="value"
                  :disabled="isChanging"
                  :class="getColor(row, column)"
                  :title="getOriginal(row, column)"
                  :aria-label="`Row ${row}, column ${column + 1}`"
                  @change="correct(row, column, $event.target.value)"
                  @keydown.enter="$event.target.blur()"
                />
              </td>
            </tr>
          </tbody>
        </table>
      </div>
    </template>
    <v-alert v-else type="success" dense text>No cell to correct.</v-alert>
  </div>
</template>

<script>
import FindingAlerts from "@/components/upload/FindingAlerts.vue";
import { mapGetters, mapState } from "vuex";

// Number of rows shown above and below the wrong cell.
const ROWS_AROUND = 5;

export default {
  name: "CellNavigator",
  components: { FindingAlerts },
  props: {
    specimenId: { type: String, required: true },
  },
  data() {
    return {
      // The place in the file. When a cell is corrected, we continue from here.
      place: { row: 0, column: 0 },
      headers: [],
      rows: [],
    };
  },
  computed: {
    ...mapState("upload", ["forms", "isChanging"]),
    ...mapGetters("upload", ["sentSpecimens"]),
    edits() {
      return this.sentSpecimens.find(({ id }) => id === this.specimenId)
        .cellEdits;
    },
    // The wrong cells in the order of the file. One cell can have several problems.
    cells() {
      const cells = new Map();
      for (const finding of this.forms[this.specimenId].findings) {
        const {
          scope,
          row_number: row,
          column_index: column,
        } = finding.location;
        if (scope !== "cell") continue;
        const key = this.getKey(row, column);
        if (!cells.has(key)) cells.set(key, { row, column, findings: [] });
        cells.get(key).findings.push(finding);
      }
      return [...cells.values()];
    },
    index() {
      const { row, column } = this.place;
      const next = this.cells.findIndex(
        (cell) => cell.row > row || (cell.row === row && cell.column >= column)
      );
      return Math.max(next, 0);
    },
    current() {
      return this.cells[this.index];
    },
    currentKey() {
      return this.current && this.getKey(this.current.row, this.current.column);
    },
  },
  watch: {
    currentKey: { handler: "showCurrent", immediate: true },
  },
  methods: {
    getKey: (row, column) => `${row}:${column}`,
    async showCurrent() {
      if (!this.current) return;
      const { row, column } = this.current;
      const key = this.currentKey;
      this.place = { row, column };
      const answer = await this.$store.dispatch("upload/getRows", {
        id: this.specimenId,
        firstRow: row - ROWS_AROUND,
        lastRow: row + ROWS_AROUND,
      });
      // The user can already be at another cell.
      if (!answer || key !== this.currentKey) return;
      this.headers = answer.headers;
      this.rows = answer.rows;
      await this.$nextTick();
      this.$refs[key]?.[0].select();
    },
    move(step) {
      const count = this.cells.length;
      this.place = this.cells[(this.index + step + count) % count];
    },
    correct(row, column, value) {
      return this.sendCorrections([
        { row_number: row, column_index: column, new_value: value },
      ]);
    },
    undoAll() {
      this.place = { row: 0, column: 0 };
      return this.sendCorrections(
        this.edits.map(({ row_number, column_index, old_value }) => ({
          row_number,
          column_index,
          new_value: old_value,
        }))
      );
    },
    async sendCorrections(newValues) {
      const key = this.currentKey;
      await this.$store.dispatch("upload/correctCells", {
        id: this.specimenId,
        newValues,
      });
      // If the place changed, the rows are already on their way.
      if (key === this.currentKey) this.showCurrent();
    },
    findEdit(row, column) {
      return this.edits.find(
        (edit) => edit.row_number === row && edit.column_index === column
      );
    },
    getOriginal(row, column) {
      const edit = this.findEdit(row, column);
      return edit && `In your file: "${edit.old_value}"`;
    },
    getColor(row, column) {
      const cell = this.cells.find(
        (item) => item.row === row && item.column === column
      );
      if (cell) {
        const isError = cell.findings.some(
          ({ severity }) => severity === "error"
        );
        const border = cell === this.current ? "current" : "";
        return `${isError ? "red" : "orange"} lighten-4 ${border}`;
      }
      return this.findEdit(row, column) ? "blue lighten-4" : "";
    },
  },
};
</script>

<style scoped>
.table-area {
  overflow-x: auto;
}
table {
  border-collapse: collapse;
}
th,
td {
  border: 1px solid rgba(0, 0, 0, 0.12);
  white-space: nowrap;
}
th {
  padding: 2px 8px;
  text-align: left;
}
input {
  min-width: 110px;
  padding: 2px 8px;
  width: 100%;
}
.current {
  outline: 2px solid currentColor;
}
</style>
