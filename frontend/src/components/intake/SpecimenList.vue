<!-- The list of the specimens: choose, add, move and delete. -->
<template>
  <v-card outlined>
    <v-card-title class="text-subtitle-1">
      Specimens
      <v-spacer />
      <v-btn color="primary" small depressed @click="addSpecimen">
        <v-icon left small>mdi-plus</v-icon>
        Add
      </v-btn>
    </v-card-title>
    <v-list dense>
      <v-list-item-group
        :value="selectedId"
        color="primary"
        mandatory
        @change="selectSpecimen"
      >
        <v-list-item
          v-for="(item, index) in items"
          :key="item.id"
          :value="item.id"
        >
          <v-list-item-content>
            <v-list-item-title>
              {{ index + 1 }}. {{ item.name || "(no name yet)" }}
            </v-list-item-title>
            <v-list-item-subtitle>
              {{ item.fileName || "No data file" }}
            </v-list-item-subtitle>
          </v-list-item-content>
          <v-list-item-action class="flex-row align-center">
            <v-chip v-if="item.errors" color="error" title="Errors" x-small>
              {{ item.errors }}
            </v-chip>
            <v-chip
              v-if="item.warnings"
              color="warning"
              class="ml-1"
              title="Warnings"
              x-small
            >
              {{ item.warnings }}
            </v-chip>
            <v-icon v-if="!item.errors" color="success" class="ml-1" small>
              mdi-check-circle
            </v-icon>
            <v-btn
              :disabled="index === 0"
              title="Move up"
              icon
              x-small
              @click.stop="moveSpecimen({ id: item.id, position: index - 1 })"
            >
              <v-icon small>mdi-arrow-up</v-icon>
            </v-btn>
            <v-btn
              :disabled="index === items.length - 1"
              title="Move down"
              icon
              x-small
              @click.stop="moveSpecimen({ id: item.id, position: index + 1 })"
            >
              <v-icon small>mdi-arrow-down</v-icon>
            </v-btn>
            <v-btn title="Delete" icon x-small @click.stop="askDelete(item)">
              <v-icon small>mdi-delete</v-icon>
            </v-btn>
          </v-list-item-action>
        </v-list-item>
      </v-list-item-group>
    </v-list>

    <v-dialog v-model="isAsking" max-width="440">
      <v-card>
        <v-card-title>Delete this specimen?</v-card-title>
        <v-card-text>
          The form and the data file of "{{ toDelete.name || "(no name yet)" }}"
          will be deleted. This cannot be undone.
        </v-card-text>
        <v-card-actions>
          <v-spacer />
          <v-btn text @click="isAsking = false">Cancel</v-btn>
          <v-btn color="error" depressed @click="confirmDelete">Delete</v-btn>
        </v-card-actions>
      </v-card>
    </v-dialog>
  </v-card>
</template>

<script>
import { mapActions, mapGetters, mapMutations, mapState } from "vuex";

export default {
  name: "SpecimenList",
  data() {
    return { isAsking: false, toDelete: {} };
  },
  computed: {
    ...mapState("intake", ["forms", "selectedId", "specimens"]),
    ...mapGetters("intake", ["countFindings"]),
    items() {
      return this.specimens.map(({ id, fileName }) => ({
        id,
        fileName,
        name: this.forms[id].form.values.specimen_name,
        errors: this.countFindings(id, "error"),
        warnings: this.countFindings(id, "warning"),
      }));
    },
  },
  methods: {
    ...mapMutations("intake", ["selectSpecimen"]),
    ...mapActions("intake", ["addSpecimen", "moveSpecimen", "removeSpecimen"]),
    askDelete(item) {
      this.toDelete = item;
      this.isAsking = true;
    },
    confirmDelete() {
      this.isAsking = false;
      this.removeSpecimen(this.toDelete.id);
    },
  },
};
</script>
