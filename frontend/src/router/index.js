import Vue from "vue";
import VueRouter from "vue-router";
// route level code-splitting
// this generates a separate chunk (name.[hash].js) for each route
// which is lazy-loaded when the route is visited.
const HomeView = () =>
  import(/* webpackChunkName: "home" */ "../views/HomeView.vue");
const SearchDatabase = () =>
  import(/* webpackChunkName: "search" */ "../views/SearchDatabase.vue");
const TestsSelection = () =>
  import(
    /* webpackChunkName: "tests_selection" */ "../views/TestsSelection.vue"
  );
const TestsDashboard = () =>
  import(
    /* webpackChunkName: "tests_dashboard" */ "../views/TestsDashboard.vue"
  );
const DataUpload = () =>
  import(/* webpackChunkName: "data_upload" */ "../views/DataUpload.vue");
const NewDataUpload = () =>
  import(
    /* webpackChunkName: "new_data_upload" */ "../views/NewDataUpload.vue"
  );

const CCFatigueAnalysis = () =>
  import(
    /* webpackChunkName: "ccfatigue_analysis" */ "../views/CCFatigueAnalysis.vue"
  );
const AboutView = () =>
  import(/* webpackChunkName: "about" */ "../views/AboutView.vue");

Vue.use(VueRouter);

const routes = [
  {
    path: "/",
    name: "Root",
    redirect: { name: "Home" },
  },
  {
    path: "/home",
    name: "Home",
    component: HomeView,
  },
  {
    path: "/material_database",
    name: "MaterialDatabase",
    redirect: { name: "SearchDatabase" },
  },
  {
    path: "/material_database/search",
    name: "SearchDatabase",
    component: SearchDatabase,
  },
  {
    path: "/material_database/tests_selection",
    name: "TestsSelection",
    component: TestsSelection,
    props: (route) => ({
      // typecast experimentId to Number
      experimentId: +route.query.exp,
    }),
  },
  {
    path: "/material_database/tests_dashboard",
    name: "TestsDashboard",
    component: TestsDashboard,
    props: (route) => {
      return {
        // typecast experimentId & testIds to Array of Numbers
        experimentId: +route.query.exp,
        testIds:
          typeof route.query.tests === "string"
            ? [+route.query.tests]
            : route.query.tests.map((item) => +item),
      };
    },
  },
  {
    path: "/material_database/data_upload",
    name: "DataUpload",
    component: DataUpload,
  },
  // Temporary address, not in the menu: this page will replace the previous one.
  {
    path: "/material_database/new_data_upload",
    name: "NewDataUpload",
    component: NewDataUpload,
  },
  {
    path: "/ccfatigue_analysis",
    name: "CCFatigueAnalysis",
    component: CCFatigueAnalysis,
  },
  {
    path: "/about",
    name: "About",
    component: AboutView,
  },
];

const router = new VueRouter({
  mode: "history",
  base: process.env.BASE_URL,
  routes,
});

export default router;
