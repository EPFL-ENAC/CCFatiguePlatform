<!-- A list of points (x, y), as long as the user wants. -->
<template>
  <div class="mb-2">
    <div class="text-body-2">{{ label }}</div>
    <div class="text-caption text--secondary mb-1">{{ hint }}</div>
    <div
      v-for="(point, index) in points"
      :key="index"
      class="d-flex align-center mb-2"
    >
      <span class="text-caption mr-3">{{ index + 1 }}</span>
      <v-text-field
        v-for="axis in ['x', 'y']"
        :key="axis"
        :value="point[axis]"
        :label="axis"
        class="mr-2"
        inputmode="decimal"
        hide-details
        dense
        outlined
        @input="changePoint(index, axis, $event)"
        @blur="$emit('leave')"
      />
      <v-btn icon small title="Remove this point" @click="removePoint(index)">
        <v-icon small>mdi-delete</v-icon>
      </v-btn>
    </div>
    <v-btn small text color="primary" @click="addPoint">
      <v-icon left small>mdi-plus</v-icon>
      Add a point
    </v-btn>
    <div
      v-for="message in errorMessages"
      :key="message"
      class="text-caption error--text"
    >
      {{ message }}
    </div>
  </div>
</template>

<script>
export default {
  name: "PointList",
  props: {
    points: { type: Array, required: true },
    label: { type: String, required: true },
    hint: { type: String, required: true },
    errorMessages: { type: Array, required: true },
  },
  methods: {
    changePoint(index, axis, text) {
      const points = [...this.points];
      points[index] = { ...points[index], [axis]: text };
      this.$emit("change", points);
    },
    addPoint() {
      this.$emit("change", [...this.points, { x: "", y: "" }]);
    },
    removePoint(index) {
      this.$emit(
        "change",
        this.points.filter((point, other) => other !== index)
      );
    },
  },
};
</script>
