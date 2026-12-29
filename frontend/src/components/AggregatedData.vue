<!--
  The S-N graph and the table of aggregated fatigue data: one point for each specimen.

  All the points are loaded at once, because the graph must show the whole experiment.
-->
<template>
  <v-row justify="center" class="mt-4 mb-5">
    <v-col cols="12" md="8">
      <v-card>
        <v-card-title>S-N data</v-card-title>
        <v-card-text>
          <v-progress-linear v-if="!points" indeterminate />
          <simple-chart
            v-else
            :series="series"
            x-axis-name="Number of cycles"
            x-axis-type="log"
            y-axis-name="Maximum Stress [MPa]"
          />
          <p v-if="hasRunOuts" class="mb-0">
            Empty symbols are run-outs: the test stopped before the specimen
            broke.
          </p>
        </v-card-text>
      </v-card>
    </v-col>
    <v-col cols="12">
      <v-data-table
        :headers="headers"
        :items="points ?? []"
        :loading="!points"
        item-key="id"
      >
        <template #[`item.run_out`]="{ value }">
          {{ value ? "Yes" : "No" }}
        </template>
        <template #no-data>No test for this experiment</template>
      </v-data-table>
    </v-col>
  </v-row>
</template>

<script>
import SimpleChart from "@/components/charts/SimpleChart.vue";

// The shape also tells the R ratios apart, for those who do not see the colors.
const SYMBOLS = ["circle", "triangle", "rect", "diamond", "roundRect"];

export default {
  name: "AggregatedData",
  components: { SimpleChart },
  props: {
    points: { type: Array, default: null }, // null: not loaded yet
  },
  data() {
    return {
      headers: [
        { text: "Specimen Number", value: "sequential_number" },
        { text: "R ratio", value: "stress_ratio" },
        { text: "Maximum Stress [MPa]", value: "maximum_stress" },
        { text: "Cycles", value: "number_of_cycles" },
        { text: "Run Out", value: "run_out" },
      ],
    };
  },
  computed: {
    hasRunOuts() {
      return (this.points ?? []).some((point) => point.run_out);
    },
    // One series for each R ratio.
    series() {
      const ratios = [...new Set(this.points.map((p) => p.stress_ratio))];
      return ratios
        .sort((a, b) => a - b)
        .map((ratio, index) => {
          const symbol = SYMBOLS[index % SYMBOLS.length];
          return {
            type: "scatter",
            name: `R = ${ratio}`,
            symbol,
            symbolSize: 10,
            data: this.points
              .filter((point) => point.stress_ratio === ratio)
              .map((point) => ({
                value: [point.number_of_cycles, point.maximum_stress],
                symbol: point.run_out ? getEmptySymbol(symbol) : symbol,
              })),
          };
        });
    },
  },
};

// The chart library calls "emptyCircle" a circle that is not filled.
function getEmptySymbol(symbol) {
  return `empty${symbol[0].toUpperCase()}${symbol.slice(1)}`;
}
</script>
