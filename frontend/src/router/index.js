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

const CCFatigueAnalysis = () =>
  import(
    /* webpackChunkName: "ccfatigue_analysis" */ "../views/CCFatigueAnalysis.vue"
  );
const AdminView = () =>
  import(/* webpackChunkName: "admin" */ "../views/AdminView.vue");
const SubmissionList = () =>
  import(
    /* webpackChunkName: "admin" */ "../components/admin/SubmissionList.vue"
  );
const PublishedData = () =>
  import(
    /* webpackChunkName: "admin" */ "../components/admin/PublishedData.vue"
  );
const AdminList = () =>
  import(/* webpackChunkName: "admin" */ "../components/admin/AdminList.vue");
const SubmissionReview = () =>
  import(
    /* webpackChunkName: "admin" */ "../components/admin/SubmissionReview.vue"
  );
const AboutView = () =>
  import(/* webpackChunkName: "about" */ "../views/AboutView.vue");

Vue.use(VueRouter);

// The address contains one test, or several.
const getTestIds = (route) => [route.query.tests].flat().map(Number);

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
        testIds: getTestIds(route),
      };
    },
  },
  {
    path: "/material_database/data_upload",
    name: "DataUpload",
    component: DataUpload,
  },
  {
    path: "/ccfatigue_analysis",
    name: "CCFatigueAnalysis",
    component: CCFatigueAnalysis,
  },
  // There is no link to it in the menu.
  {
    path: "/admin",
    component: AdminView,
    children: [
      { path: "", name: "Admin", component: SubmissionList },
      {
        path: "published_data",
        name: "PublishedData",
        component: PublishedData,
      },
      { path: "admins", name: "AdminList", component: AdminList },
      {
        path: "submissions/:id",
        name: "SubmissionReview",
        component: SubmissionReview,
        props: (route) => ({ submissionId: +route.params.id }),
      },
      // The pages of the visitors, with a dataset that they cannot see yet.
      {
        path: "submissions/:id/tests_selection",
        name: "SubmissionTests",
        component: TestsSelection,
        props: (route) => ({ submissionId: +route.params.id }),
      },
      {
        path: "submissions/:id/tests_dashboard",
        name: "SubmissionDashboard",
        component: TestsDashboard,
        props: (route) => ({
          submissionId: +route.params.id,
          testIds: getTestIds(route),
        }),
      },
    ],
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
