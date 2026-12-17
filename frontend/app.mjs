import { main } from "./output-es/Main/index.js";

main({
  exam: () => import("./output-es/Lainbit.View.Exam/index.js").then((found) => found.mkExam),
})();
