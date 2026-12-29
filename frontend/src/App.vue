<template>
  <v-app>
    <v-app-bar app class="custom-app-bar text-white" dense color="secondary">
      <!-- The logo replaces a home button. -->
      <router-link :to="{ name: 'Home' }" class="home-link ml-2 mr-6">
        <v-img
          src="/img/GR_MecLogo.png"
          alt="GR-MeC, back to the home page"
          max-height="60"
          contain
        ></v-img>
      </router-link>
      <!-- Optional: the home page has no tab, so no tab is selected there. -->
      <!-- Hidden and not removed in a small window, to keep the selected tab. -->
      <v-tabs v-model="activeTab" class="d-none d-md-block" optional>
        <v-tab :to="{ name: 'MaterialDatabase' }">
          <v-menu offset-y open-on-hover>
            <template #activator="{ on }">
              <v-btn
                class="text-white"
                color="secondary"
                elevation="0"
                v-on="on"
              >
                Material database
              </v-btn>
            </template>
            <v-list color="secondary">
              <v-list-item>
                <v-list-item-title>
                  <v-btn
                    color="secondary"
                    elevation="0"
                    :to="{ name: 'SearchDatabase' }"
                  >
                    Search database
                  </v-btn>
                </v-list-item-title>
              </v-list-item>
              <v-list-item>
                <v-list-item-title>
                  <v-btn
                    color="secondary"
                    elevation="0"
                    :to="{ name: 'DataUpload' }"
                  >
                    Data upload
                  </v-btn>
                </v-list-item-title>
              </v-list-item>
            </v-list>
          </v-menu>
        </v-tab>
        <v-tab :to="{ name: 'CCFatigueAnalysis' }" exact class="text-white">
          <em>CCfatigue</em>&nbsp;analysis
        </v-tab>
        <v-tab :to="{ name: 'About' }" exact class="text-white">
          <v-icon>mdi-information</v-icon>
        </v-tab>
      </v-tabs>

      <!-- In a small window, the tabs do not fit: a button opens a list. -->
      <v-spacer class="d-md-none"></v-spacer>
      <v-menu offset-y left>
        <template #activator="{ on, attrs }">
          <v-app-bar-nav-icon
            class="d-md-none"
            aria-label="Menu"
            v-bind="attrs"
            v-on="on"
          ></v-app-bar-nav-icon>
        </template>
        <v-list class="d-md-none" color="secondary" dark>
          <v-list-item
            v-for="{ title, name } in menuPages"
            :key="name"
            :to="{ name }"
          >
            <v-list-item-title>{{ title }}</v-list-item-title>
          </v-list-item>
        </v-list>
      </v-menu>
    </v-app-bar>

    <v-main>
      <disclaimer-component
        title="Under development"
        details="This platform is under active development.
          Go to the about tab if you want to report bugs and suggestions."
        :timeout="3000"
      />
      <router-view />
    </v-main>
  </v-app>
</template>

<script>
import DisclaimerComponent from "@/components/DisclaimerComponent.vue";

export default {
  name: "App",
  components: {
    DisclaimerComponent,
  },
  data() {
    return {
      activeTab: undefined,
      menuPages: [
        { title: "Search database", name: "SearchDatabase" },
        { title: "Data upload", name: "DataUpload" },
        { title: "CCfatigue analysis", name: "CCFatigueAnalysis" },
        { title: "About", name: "About" },
      ],
    };
  },
  watch: {
    // Vuetify keeps the last tab selected on a page without a tab.
    $route(route) {
      if (route.name === "Home") this.activeTab = undefined;
    },
  },
};
</script>

<!-- <style scoped lang="scss"></style> -->

<style lang="scss">
.custom-app-bar,
.custom-app-bar * {
  color: white !important;
}
.home-link {
  flex: none;
  width: 200px;
}
.v-btn .v-btn__content,
.v-tab,
.v-tab .v-btn__content {
  text-transform: none !important;
  font-size: 1.1rem !important;
}
</style>
