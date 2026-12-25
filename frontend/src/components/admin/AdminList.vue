<!-- The people who can log in to the admin pages. -->
<template>
  <v-card outlined>
    <v-card-title>Admins</v-card-title>
    <v-card-text>
      <v-alert v-if="error" type="error" text>{{ error }}</v-alert>
      <v-simple-table>
        <thead>
          <tr>
            <th>Name</th>
            <th>Email</th>
            <th />
          </tr>
        </thead>
        <tbody>
          <tr v-for="admin in admins" :key="admin.id">
            <td>{{ admin.name }}</td>
            <td>{{ admin.email }}</td>
            <td class="text-right">
              <!-- There is always at least one admin. -->
              <v-btn
                small
                text
                color="error"
                :disabled="admins.length === 1"
                @click="askToRemove(admin)"
              >
                Remove
              </v-btn>
            </td>
          </tr>
        </tbody>
      </v-simple-table>

      <form class="d-flex align-center mt-6" @submit.prevent="add">
        <v-text-field
          v-model="name"
          label="First and last name"
          class="mr-4"
          dense
          hide-details
          outlined
        />
        <v-text-field
          v-model="email"
          label="EPFL email"
          class="mr-4"
          dense
          hide-details
          outlined
        />
        <v-btn
          type="submit"
          color="primary"
          depressed
          :disabled="!name.trim() || !email.trim()"
          :loading="isAdding"
        >
          Add
        </v-btn>
      </form>
    </v-card-text>

    <confirm-dialog
      ref="remove"
      title="Remove this admin?"
      label="Remove"
      :action="remove"
    >
      {{ toRemove.email }} will lose the access to the admin pages immediately.
    </confirm-dialog>
  </v-card>
</template>

<script>
import ConfirmDialog from "@/components/admin/ConfirmDialog.vue";
import { describeError } from "@/utils/describeError";

export default {
  name: "AdminList",
  components: { ConfirmDialog },
  data() {
    return {
      admins: [],
      email: "",
      error: "",
      isAdding: false,
      name: "",
      toRemove: {},
    };
  },
  created() {
    this.load();
  },
  methods: {
    async load() {
      try {
        this.admins = await this.$adminApi.getAdmins();
      } catch (error) {
        this.error = describeError(error);
      }
    },
    async add() {
      this.error = "";
      this.isAdding = true;
      try {
        const name = this.name.trim();
        await this.$adminApi.addAdmin({ email: this.email, name });
        this.name = "";
        this.email = "";
        await this.load();
      } catch (error) {
        this.error = describeError(error);
      }
      this.isAdding = false;
    },
    askToRemove(admin) {
      this.toRemove = admin;
      this.$refs.remove.open();
    },
    async remove() {
      await this.$adminApi.removeAdmin(this.toRemove.id);
      await this.load();
    },
  },
};
</script>
