import { main } from "./output/Main/index.js";

main({
  exam: () => import("./output/Lainbit.View.Exam/index.js").then((found) => found.mkExam),
})();
