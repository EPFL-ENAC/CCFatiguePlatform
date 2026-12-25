<!-- The page of the admins. Without a login, it only shows the login button. -->
<template>
  <v-container>
    <v-card class="mb-4" outlined>
      <v-card-text class="d-flex align-center flex-wrap">
        <h1 class="text-h6 text--primary mr-4">Admin</h1>
        <v-spacer />
        <template v-if="admin">
          <span class="mr-4">{{ admin.name || admin.email }}</span>
          <v-btn small outlined @click="logOut">Log out</v-btn>
        </template>
      </v-card-text>
      <v-tabs v-if="admin" class="px-2">
        <v-tab :to="{ name: 'Admin' }" exact>Submissions</v-tab>
        <v-tab :to="{ name: 'PublishedData' }">Published data</v-tab>
        <v-tab :to="{ name: 'AdminList' }">Admins</v-tab>
      </v-tabs>
    </v-card>

    <v-alert v-if="error" type="error" text>
      {{ error }}
      <v-btn class="ml-2" small depressed @click="load">Try again</v-btn>
    </v-alert>
    <div v-else-if="isLoading" class="text-center pa-8">
      <v-progress-circular indeterminate color="primary" />
    </div>
    <router-view v-else-if="admin" />
    <template v-else>
      <v-alert v-if="refusal" type="warning" text>{{ refusal }}</v-alert>
      <p>This page is only for the admins of CCFatigue.</p>
      <v-btn color="primary" depressed :href="loginUrl">
        Log in with your EPFL account
      </v-btn>
    </template>
  </v-container>
</template>

<script>
// The backend gives the reason in the address of the page.
const REFUSALS = new Map([
  ["unavailable", "The login with an EPFL account is not available yet."],
  ["not_admin", "Your account is not in the list of admins."],
]);

export default {
  name: "AdminView",
  data() {
    return {
      admin: null, // { email, name }
      error: "",
      isLoading: true,
      loginUrl: `${process.env.VUE_APP_API_URL}auth/login`,
    };
  },
  computed: {
    refusal() {
      return REFUSALS.get(this.$route.query.refused);
    },
  },
  created() {
    this.load();
  },
  methods: {
    async load() {
      this.error = "";
      this.isLoading = true;
      try {
        this.admin = await this.$authApi.getLoggedInAdmin();
      } catch (error) {
        // 401: nobody is logged in, which is not a problem.
        if (error.status !== 401) this.error = "The server does not answer.";
      }
      this.isLoading = false;
    },
    async logOut() {
      try {
        await this.$authApi.logout();
        this.admin = null;
      } catch {
        this.error = "The server does not answer. You are still logged in.";
      }
    },
  },
};
</script>
