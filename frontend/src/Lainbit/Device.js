const PAGE = "lainbit.page.";
const PROGRESS = "lainbit.progress";
const WELCOMED = "lainbit.welcomed";
const EXAM = "lainbit.exam";
const LESSONS = "lainbit.lessons";
const FORMAT = "lainbit-1";
const PROPERTIES = ["icone", "cor", "capa", "fixada", "dentro", "ordem"];
const NEW_PER_DAY = 15;
const MORE = 10;
const SAME_QUESTION = 0.75;
const SAME_ANSWER = 0.4;
const HOLE = /```[\s\S]*?```|`[^`]*`|\$\$[\s\S]*?\$\$|\$[^$]*\$|\{\{([\s\S]+?)\}\}/g;
const DAY = /^\d{4}-\d{2}-\d{2}$/;

const WELCOME = {
  name: "Comece por aqui",
  blocks: [
    [0, "icone:: 🌸\ncor:: rosa"],
    [0, "Esta página é sua. Mude, apague, faça o que quiser."],
    [0, "Digite `/` numa linha vazia para ver tudo que dá para inserir"],
    [0, "Escreva `[[` para ligar esta página a outra"],
    [0, "Marque `#card` numa pergunta e escreva a resposta dentro dela. Ela aparece em Revisar"],
    [0, "Quanto é $2^{10}$? #card"],
    [1, "$1024$"],
    [0, "Para esconder um pedaço da frase, use chaves duplas"],
    [0, "A {{mitocôndria}} faz a respiração celular #card"],
    [0, "Para treinar como na prova, escreva as alternativas como tarefas e marque a certa"],
    [0, "Qual destes biomas só existe no Brasil? #card"],
    [1, "TODO Pampa"],
    [1, "TODO Pantanal"],
    [1, "DONE Caatinga"],
    [1, "TODO Mata Atlântica"],
    [1, "A Caatinga ocupa perto de 10% do país, quase toda no Nordeste."],
    [0, "Estuda para o vestibular? Abra Hoje e monte seu plano. Estuda computação? Abra Computação na lateral"],
  ].map(([indent, text]) => ({ indent, text })),
};

export const active = globalThis.document?.querySelector('meta[name="storage"]')?.content === "device";

const keyOf = (name) => name.trim().toLowerCase();

const dateText = (date) => date.toLocaleDateString("sv-SE");

const today = () => dateText(new Date());

const addDays = (day, count) => {
  const [year, month, date] = day.split("-").map(Number);
  return dateText(new Date(year, month - 1, date + count, 12));
};

const daysBetween = (from, to) => Math.round((Date.parse(`${to}T12:00Z`) - Date.parse(`${from}T12:00Z`)) / 86_400_000);

const isJournal = (name) => DAY.test(name) && addDays(name, 0) === name;

const readJson = (key, fallback) => {
  const text = localStorage.getItem(key);
  return text === null ? fallback : JSON.parse(text);
};

const writeJson = (key, value) => {
  try {
    localStorage.setItem(key, JSON.stringify(value));
  } catch {
    throw new Error("Este navegador não deixou salvar, talvez por falta de espaço. Baixe uma cópia das suas notas em Personalizar.");
  }
};

const names = () =>
  Array.from({ length: localStorage.length }, (_, index) => localStorage.key(index))
    .filter((key) => key.startsWith(PAGE))
    .map((key) => key.slice(PAGE.length))
    .sort((a, b) => (keyOf(a) < keyOf(b) ? -1 : 1));

const existing = (name) => names().find((other) => keyOf(other) === keyOf(name)) ?? name;

const readPage = (name) => ({ name, blocks: readJson(PAGE + name, []) });

const readPages = () => names().map(readPage);

const writePage = ({ name, blocks }) => writeJson(PAGE + name, blocks);

const upgraded = (card) => {
  if (!("ease" in card)) return card;
  const last = addDays(card.due, -card.interval);
  return {
    stability: Math.max(0.5, card.interval),
    difficulty: Math.min(10, Math.max(1, 5 + ((2.5 - card.ease) / 1.2) * 4)),
    lapses: 0,
    last,
    due: card.due,
    born: last,
  };
};

const upgradedAll = (cards) => Object.fromEntries(Object.entries(cards).map(([id, card]) => [id, upgraded(card)]));

const readProgress = () => {
  const progress = readJson(PROGRESS, { topics: {}, cards: {}, activity: {}, reviews: 0 });
  return { ...progress, cards: upgradedAll(progress.cards) };
};

const reviseProgress = (change) => {
  const progress = readProgress();
  change(progress);
  writeJson(PROGRESS, progress);
  return progress;
};

const propertyOf = (line) => {
  const at = line.indexOf(":: ");
  const key = line.slice(0, at);
  const value = line.slice(at + 3).trim();
  return at > 0 && PROPERTIES.includes(key) && value !== "" ? [key, value] : null;
};

const propertiesOf = (blocks) => {
  const found = (blocks[0]?.text ?? "").split("\n").map(propertyOf);
  return found.every((entry) => entry !== null) ? Object.fromEntries(found) : {};
};

const withoutProperties = (text) =>
  text.split("\n").filter((line) => propertyOf(line) === null).join("\n");

const linksIn = (text) =>
  [...text.matchAll(/\[\[([\s\S]*?)\]\]/g)].map((match) => match[1].trim()).filter((name) => name !== "");

const renameLinks = (old, to, text) =>
  text.replace(/\[\[([\s\S]*?)\]\]/g, (link, name) => (keyOf(name) === keyOf(old) ? `[[${to}]]` : link));

const normalize = (blocks) => {
  let open = [];
  return blocks.map(({ indent, text }) => {
    open = open.filter((level) => level < indent);
    const depth = open.length;
    open.push(indent);
    return { indent: depth, text };
  });
};

const infoOf = ({ name, blocks }) => ({
  name,
  journal: isJournal(name),
  preview:
    blocks
      .map((block) => withoutProperties(block.text).trim())
      .find((text) => text !== "" && !text.startsWith("```"))
      ?.split("\n")[0] ?? "",
  links: [...new Map(blocks.flatMap((block) => linksIn(block.text)).map((link) => [keyOf(link), link])).values()],
  properties: propertiesOf(blocks),
});

const backlinksTo = (target) =>
  readPages()
    .filter((page) => keyOf(page.name) !== keyOf(target))
    .flatMap((page) => page.blocks.map((block) => ({ page: page.name, text: withoutProperties(block.text) })))
    .filter(({ text }) => linksIn(text).some((link) => keyOf(link) === keyOf(target)));

const holesIn = (text) => [...text.matchAll(HOLE)].filter((match) => match[1] !== undefined);

const fillHoles = (text, fill) => {
  let index = -1;
  return text.replace(HOLE, (whole, inside) => {
    if (inside === undefined) return whole;
    index += 1;
    return fill(inside, index);
  });
};

const clozes = (text, answer) =>
  holesIn(text).map((_, chosen) => ({
    front: fillHoles(text, (inside, index) => (index === chosen ? "{{?}}" : inside)),
    back: [{ indent: 0, text: fillHoles(text, (inside, index) => (index === chosen ? `{{${inside}}}` : inside)) }, ...answer],
    options: null,
  }));

const isAlternative = ({ indent, text }) => indent === 0 && /^(TODO|DONE) ./.test(text);

const quiz = (front, answer) => {
  const alternatives = answer.filter(isAlternative);
  const right = alternatives.filter(({ text }) => text.startsWith("DONE "));
  if (alternatives.length < 2 || right.length !== 1) return { front, back: answer, options: null };
  return {
    front,
    back: normalize(answer.filter((block) => !isAlternative(block))),
    options: alternatives.map(({ text }) => ({ text: text.slice(5), right: text.startsWith("DONE ") })),
  };
};

const cardsIn = ({ name, blocks }) =>
  blocks.flatMap((block, index) => {
    if (!block.text.split(/\s+/).includes("#card")) return [];
    const rest = blocks.slice(index + 1);
    const end = rest.findIndex((other) => other.indent <= block.indent);
    const inside = end === -1 ? rest : rest.slice(0, end);
    const answer = normalize(inside.map(({ indent, text }) => ({ indent, text: withoutProperties(text) })));
    const question = withoutProperties(block.text).replaceAll("#card", "").trim();
    const hasAnswer = answer.some(({ text }) => text.trim() !== "");
    const found = holesIn(question).length > 0 ? clozes(question, answer) : hasAnswer ? [quiz(question, answer)] : [];
    return found.map((card) => ({ ...card, cardId: `${keyOf(name)}::${card.front}`, page: name }));
  });

const allCards = () => [...new Map(readPages().flatMap(cardsIn).map((card) => [card.cardId, card])).values()];

const pairsOf = (text) => {
  const letters = text.toLowerCase().replace(/\s+/g, " ");
  return Array.from({ length: Math.max(0, letters.length - 1) }, (_, index) => letters.slice(index, index + 2));
};

const likeness = (a, b) => {
  if (a === b) return 1;
  const [left, right] = [pairsOf(a), pairsOf(b)];
  const spare = new Map();
  for (const pair of right) spare.set(pair, (spare.get(pair) ?? 0) + 1);
  const shared = left.filter((pair) => {
    const count = spare.get(pair) ?? 0;
    if (count > 0) spare.set(pair, count - 1);
    return count > 0;
  });
  return (2 * shared.length) / Math.max(1, left.length + right.length);
};

const answerOf = ({ back, options }) => JSON.stringify([back, options]);

const followEdits = (before) => {
  const oldAnswers = new Map(before.map((card) => [card.cardId, answerOf(card)]));
  const { cards } = readProgress();
  const alive = allCards();
  const ids = new Set(alive.map(({ cardId }) => cardId));
  const lost = Object.keys(cards).filter((id) => !ids.has(id));
  const unknown = alive.filter(({ cardId }) => !(cardId in cards));
  if (lost.length === 0 || unknown.length === 0) return;
  const matches = unknown
    .flatMap((card) => {
      const { cardId, page, front } = card;
      const prefix = `${keyOf(page)}::`;
      const answer = answerOf(card);
      return lost.map((id) => {
        const moved = id.endsWith(`::${front}`);
        const close = moved ? 1 : id.startsWith(prefix) ? likeness(id.slice(prefix.length), front) : 0;
        return { from: id, to: cardId, score: close >= SAME_ANSWER && oldAnswers.get(id) === answer ? 1 + close : close };
      });
    })
    .filter(({ score }) => score >= SAME_QUESTION)
    .sort((a, b) => b.score - a.score);
  if (matches.length === 0) return;
  reviseProgress((progress) => {
    for (const { from, to } of matches) {
      if (!(from in progress.cards) || to in progress.cards) continue;
      progress.cards[to] = progress.cards[from];
      delete progress.cards[from];
    }
  });
};

const studyPlan = () => {
  const { cards, extra } = readProgress();
  const alive = allCards();
  const started = Object.values(cards).filter(({ born }) => born === today()).length;
  const allowed = Math.max(0, NEW_PER_DAY + (extra?.day === today() ? extra.count : 0) - started);
  const known = alive.filter(({ cardId }) => cardId in cards);
  const fresh = alive.filter(({ cardId }) => !(cardId in cards));
  const overdue = ({ cardId }) => daysBetween(cards[cardId].last, today()) / cards[cardId].stability;
  const due = known.filter(({ cardId }) => cards[cardId].due <= today()).sort((a, b) => overdue(b) - overdue(a));
  return { cards, known, due, fresh: fresh.slice(0, allowed), waiting: Math.max(0, fresh.length - allowed), total: alive.length };
};

const dueCards = () => {
  const { cards, due, fresh } = studyPlan();
  const remembered = ({ cardId }) => {
    const { stability, difficulty, lapses, last } = cards[cardId];
    return { memory: { stability, difficulty, lapses }, elapsed: daysBetween(last, today()) };
  };
  return [
    ...due.map((card) => ({ ...card, ...remembered(card) })),
    ...fresh.map((card) => ({ ...card, memory: null, elapsed: 0 })),
  ];
};

const dueCount = () => {
  const { due, fresh } = studyPlan();
  return due.length + fresh.length;
};

const ahead = () => {
  const { cards, known, waiting, total } = studyPlan();
  const tomorrow = addDays(today(), 1);
  return { tomorrow: known.filter(({ cardId }) => cards[cardId].due === tomorrow).length, waiting, cards: total };
};

const more = () => {
  reviseProgress((progress) => {
    const before = progress.extra?.day === today() ? progress.extra.count : 0;
    progress.extra = { day: today(), count: before + MORE };
  });
  return dueCards();
};

const act = (progress, count) => {
  progress.activity[today()] = (progress.activity[today()] ?? 0) + count;
};

const touch = () => {
  if (!(readProgress().activity[today()] > 0)) reviseProgress((progress) => act(progress, 1));
  return dueCount();
};

const answered = [];

const review = (reviewer, { cardId, grade }) => {
  if (!allCards().some((card) => card.cardId === cardId)) throw new Error("Esse cartão não existe mais nas suas notas.");
  reviseProgress((progress) => {
    const before = progress.cards[cardId] ?? null;
    const elapsed = before === null ? 0 : Math.max(0, daysBetween(before.last, today()));
    const { memory, days } = reviewer(grade)(elapsed)(before);
    progress.cards[cardId] = { ...memory, last: today(), due: addDays(today(), days), born: before?.born ?? today() };
    progress.reviews += 1;
    act(progress, 1);
    answered.push({ cardId, before, day: today() });
  });
  return dueCount();
};

const takeBack = ({ cardId }) => {
  const last = answered.at(-1);
  if (last?.cardId !== cardId) throw new Error("Não dá mais para desfazer essa resposta.");
  answered.pop();
  reviseProgress((progress) => {
    if (last.before === null) delete progress.cards[cardId];
    else progress.cards[cardId] = last.before;
    progress.reviews -= 1;
    progress.activity[last.day] = Math.max(0, progress.activity[last.day] - 1);
  });
  return dueCount();
};

let curriculum = null;

const loadCurriculum = () => {
  curriculum ??= fetch("roadmap.json")
    .then((response) => (response.ok ? response.json() : Promise.reject()))
    .catch(() => {
      curriculum = null;
      throw new Error("A trilha não carregou. Confira a internet e recarregue a página.");
    });
  return curriculum;
};

const statusesOf = (topics, progress) => {
  const learned = (slug) => progress.topics[slug]?.mark === "Done";
  const started = (slug) => progress.topics[slug]?.mark === "Studying" || progress.topics[slug]?.doneGoals.length > 0;
  return new Map(
    topics.map(({ slug, prereqs }) => [
      slug,
      learned(slug) ? "Learned" : started(slug) ? "Learning" : prereqs.every(learned) ? "Available" : "Locked",
    ]),
  );
};

const tracksWith = ({ topics, tracks }, statuses) =>
  tracks.map((track) => {
    const own = topics.filter((topic) => topic.track === track.track);
    return { ...track, learned: own.filter(({ slug }) => statuses.get(slug) === "Learned").length, total: own.length };
  });

const roadmapView = async () => {
  const plan = await loadCurriculum();
  const progress = readProgress();
  const statuses = statusesOf(plan.topics, progress);
  return {
    topics: plan.topics.map((topic) => ({
      ...topic,
      goals: topic.goals.map((text) => ({ text, done: progress.topics[topic.slug]?.doneGoals.includes(text) ?? false })),
      status: statuses.get(topic.slug),
    })),
    tracks: tracksWith(plan, statuses),
  };
};

const updateTopic = async (slug, { mark = null, doneGoals }) => {
  const { topics } = await loadCurriculum();
  const topic = topics.find((other) => other.slug === slug);
  if (topic === undefined) throw new Error("Esse tópico não existe.");
  reviseProgress((progress) => {
    const old = progress.topics[slug] ?? { mark: null, doneGoals: [] };
    const goals = topic.goals.filter((goal) => doneGoals.includes(goal));
    const gained = goals.filter((goal) => !old.doneGoals.includes(goal)).length + (mark === "Done" && old.mark !== "Done" ? 1 : 0);
    progress.topics[slug] = { mark, doneGoals: goals };
    if (gained > 0) act(progress, gained);
  });
  return roadmapView();
};

const unlocksOf = (topics, slug) => {
  const seen = new Set([slug]);
  for (const current of seen) {
    for (const topic of topics) if (topic.prereqs.includes(current)) seen.add(topic.slug);
  }
  return seen.size;
};

const streakOf = ({ activity }) => {
  let day = activity[today()] > 0 ? today() : addDays(today(), -1);
  let count = 0;
  while (activity[day] > 0) {
    count += 1;
    day = addDays(day, -1);
  }
  return count;
};

const heatmapOf = ({ activity }) => {
  const weekday = (new Date().getDay() + 6) % 7;
  return Array.from({ length: 7 * 25 + weekday + 1 }, (_, index) => {
    const day = addDays(today(), index - 7 * 25 - weekday);
    return { day, count: activity[day] ?? 0 };
  });
};

const stats = async () => {
  const plan = await loadCurriculum();
  const progress = readProgress();
  const statuses = statusesOf(plan.topics, progress);
  const withStatus = (status) => plan.topics.filter(({ slug }) => statuses.get(slug) === status);
  const goals = Object.values(progress.topics).reduce((sum, topic) => sum + topic.doneGoals.length, 0);
  const marked = Object.values(progress.topics).filter((topic) => topic.mark === "Done").length;
  const xp = 100 * marked + 10 * goals + 2 * progress.reviews;
  const level = Math.floor(Math.sqrt(xp / 100)) + 1;
  const free = withStatus("Available")
    .map((topic) => ({ topic, unlocks: unlocksOf(plan.topics, topic.slug) }))
    .sort((a, b) => b.unlocks - a.unlocks)
    .map(({ topic }) => topic);
  return {
    streak: streakOf(progress),
    xp,
    level,
    levelStart: 100 * (level - 1) ** 2,
    levelEnd: 100 * level ** 2,
    dueCards: dueCount(),
    reviews: progress.reviews,
    available: free.length,
    learning: withStatus("Learning").length,
    learned: withStatus("Learned").length,
    heatmap: heatmapOf(progress),
    next: [...withStatus("Learning"), ...free]
      .slice(0, 4)
      .map(({ slug, title, summary }) => ({ slug, title, summary, status: statuses.get(slug) })),
    tracks: tracksWith(plan, statuses),
  };
};

const checkName = (name) => {
  if (name === "" || name.trim() !== name || name.length > 200) {
    throw new Error("Nome de página inválido: vazio, longo demais ou com espaço nas pontas.");
  }
};

const pageInfos = () => readPages().map(infoOf);

const getPage = (requested) => {
  checkName(requested);
  const page = readPage(existing(requested));
  return { ...page, backlinks: backlinksTo(page.name) };
};

const savePage = (requested, blocks) => {
  checkName(requested);
  const page = { name: existing(requested), blocks: normalize(blocks) };
  const before = cardsIn(readPage(page.name));
  writePage(page);
  followEdits(before);
  if (!(readProgress().activity[today()] > 0)) reviseProgress((progress) => act(progress, 1));
  return infoOf(page);
};

const renamePage = (requested, { to }) => {
  checkName(to);
  const pages = readPages();
  const current = pages.find((page) => keyOf(page.name) === keyOf(requested));
  const taken = pages.some((page) => page !== current && keyOf(page.name) === keyOf(to));
  if (current === undefined || taken || isJournal(to) || isJournal(current.name)) {
    throw new Error("Já existe uma nota com esse nome.");
  }
  const follow = ({ blocks }) => blocks.map(({ indent, text }) => ({ indent, text: renameLinks(current.name, to, text) }));
  writePage({ name: to, blocks: follow(current) });
  if (to !== current.name) localStorage.removeItem(PAGE + current.name);
  for (const page of pages) {
    if (page !== current && page.blocks.some((block) => linksIn(block.text).some((link) => keyOf(link) === keyOf(current.name)))) {
      writePage({ name: page.name, blocks: follow(page) });
    }
  }
  reviseProgress((progress) => {
    const [before, after] = [`${keyOf(current.name)}::`, `${keyOf(to)}::`];
    progress.cards = Object.fromEntries(
      Object.entries(progress.cards).map(([id, card]) => [id.startsWith(before) ? after + id.slice(before.length) : id, card]),
    );
  });
  return pageInfos();
};

const removePage = (requested) => {
  localStorage.removeItem(PAGE + existing(requested));
  return pageInfos();
};

const welcome = () => {
  if (localStorage.getItem(WELCOMED) !== null) return;
  if (names().length === 0) writePage(WELCOME);
  writeJson(WELCOMED, true);
  globalThis.navigator?.storage?.persist?.();
};

const answer = (reviewer, method, path, body) => {
  const [resource, name, action] = path.split("/").slice(2).map(decodeURIComponent);
  switch (`${method} ${resource}`) {
    case "GET roadmap":
      return roadmapView();
    case "PUT topics":
      return updateTopic(name, body);
    case "GET pages":
      return name === undefined ? pageInfos() : getPage(name);
    case "PUT pages":
      return savePage(name, body);
    case "POST pages":
      return action === "rename" ? renamePage(name, body) : null;
    case "DELETE pages":
      return removePage(name);
    case "GET review":
      return name === "ahead" ? ahead() : dueCards();
    case "POST review":
      return name === "undo" ? takeBack(body) : name === "more" ? more() : review(reviewer, body);
    case "POST activity":
      return touch();
    case "GET stats":
      return stats();
    default:
      throw new Error("Esse pedido não existe.");
  }
};

export const requestWith = (reviewer) => async (method, path, body) => {
  welcome();
  return JSON.stringify(await answer(reviewer, method, path, body === null ? null : JSON.parse(body)));
};

export const backup = () => ({ format: FORMAT, pages: readPages(), progress: readProgress(), exam: readJson(EXAM, null), lessons: readJson(LESSONS, {}) });

const isPage = (page) =>
  typeof page?.name === "string" &&
  Array.isArray(page.blocks) &&
  page.blocks.every((block) => Number.isInteger(block?.indent) && typeof block.text === "string");

const freeName = (name) => {
  const taken = new Set(names().map(keyOf));
  const base = `${name} (da cópia)`;
  let free = base;
  for (let number = 2; taken.has(keyOf(free)); number += 1) free = `${base} ${number}`;
  return free;
};

const joinProgress = (saved) =>
  reviseProgress((progress) => {
    for (const [slug, { mark, doneGoals }] of Object.entries(saved.topics)) {
      const own = progress.topics[slug] ?? { mark: null, doneGoals: [] };
      const strongest = ["Done", "Studying"].find((other) => [own.mark, mark].includes(other)) ?? null;
      progress.topics[slug] = { mark: strongest, doneGoals: [...new Set([...own.doneGoals, ...doneGoals])] };
    }
    for (const [id, card] of Object.entries(upgradedAll(saved.cards))) {
      if (!(id in progress.cards) || progress.cards[id].due < card.due) progress.cards[id] = card;
    }
    for (const [day, count] of Object.entries(saved.activity)) {
      progress.activity[day] = Math.max(progress.activity[day] ?? 0, count);
    }
    progress.reviews = Math.max(progress.reviews, saved.reviews);
  });

const isRecord = (value) => typeof value === "object" && value !== null && !Array.isArray(value);

const isExam = (exam) =>
  isRecord(exam) &&
  [exam.exams, exam.minutes, exam.essays, exam.mocks].every(Array.isArray) &&
  [exam.focus, exam.kept, exam.goals].every(isRecord) &&
  typeof exam.ready === "boolean";

const joinById = (own, saved) => [...own, ...saved.filter(({ id }) => !own.some((other) => other.id === id))];

const joinExam = (saved) => {
  const own = readJson(EXAM, null);
  if (!isExam(own)) return writeJson(EXAM, { ...saved, today: null });
  const chosen = own.ready ? own : saved;
  const later = Object.entries(saved.kept).filter(([slug, { last }]) => !(slug in own.kept) || own.kept[slug].last < last);
  writeJson(EXAM, {
    ...chosen,
    today: null,
    kept: { ...own.kept, ...Object.fromEntries(later) },
    goals: { ...saved.goals, ...own.goals },
    essays: joinById(own.essays, saved.essays),
    mocks: joinById(own.mocks, saved.mocks),
  });
};

const joinLessons = (saved) => {
  const own = readJson(LESSONS, {});
  const visits = Object.entries(saved).filter(([, visit]) => Number.isInteger(visit?.seconds));
  const joined = visits.map(([video, { mark = null, seconds }]) => [
    video,
    { mark: own[video]?.mark ?? mark, seconds: own[video]?.seconds || seconds },
  ]);
  writeJson(LESSONS, { ...own, ...Object.fromEntries(joined) });
};

export const bringBack = (text) => {
  const unreadable = new Error("Esse arquivo não é uma cópia do lainbit.");
  let saved;
  try {
    saved = JSON.parse(text);
  } catch {
    throw unreadable;
  }
  if (saved?.format !== FORMAT || !Array.isArray(saved.pages) || !saved.pages.every(isPage)) throw unreadable;
  for (const { name, blocks } of saved.pages) {
    checkName(name);
    const own = readPage(existing(name));
    const same = JSON.stringify(own.blocks) === JSON.stringify(blocks);
    const blank = own.blocks.every((block) => block.text.trim() === "");
    if (!same) writePage({ name: blank ? own.name : freeName(name), blocks });
  }
  const { topics, cards, activity, reviews } = saved.progress ?? {};
  if (topics && cards && activity && Number.isInteger(reviews)) joinProgress({ topics, cards, activity, reviews });
  if (isExam(saved.exam)) joinExam(saved.exam);
  if (isRecord(saved.lessons)) joinLessons(saved.lessons);
};

export const download = () => {
  const address = URL.createObjectURL(new Blob([JSON.stringify(backup())], { type: "application/json" }));
  const link = Object.assign(document.createElement("a"), { href: address, download: `lainbit-${today()}.json` });
  link.click();
  setTimeout(() => URL.revokeObjectURL(address), 10_000);
};

export const restore = (onError) => () => {
  const picker = Object.assign(document.createElement("input"), { type: "file", accept: ".json,application/json" });
  picker.onchange = async () => {
    try {
      bringBack(await picker.files[0].text());
      location.reload();
    } catch (problem) {
      onError(problem.message)();
    }
  };
  picker.click();
};
