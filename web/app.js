const state = {
  game: null,
  selectedCoord: null,
  busy: false
};

const els = {
  modeSelect: document.getElementById("mode-select"),
  sideSelect: document.getElementById("side-select"),
  strategySelect: document.getElementById("strategy-select"),
  depthInput: document.getElementById("depth-input"),
  sideGroup: document.getElementById("side-group"),
  strategyGroup: document.getElementById("strategy-group"),
  depthGroup: document.getElementById("depth-group"),
  newGameBtn: document.getElementById("new-game-btn"),
  statusText: document.getElementById("status-text"),
  errorText: document.getElementById("error-text"),
  boardEl: document.getElementById("board")
};

function syncMenuVisibility() {
  const isVsAI = els.modeSelect.value === "VsAIDTO";
  els.sideGroup.style.display = isVsAI ? "flex" : "none";
  els.strategyGroup.style.display = isVsAI ? "flex" : "none";
  const isMinimax = isVsAI && els.strategySelect.value === "MinimaxDTO";
  els.depthGroup.style.display = isMinimax ? "flex" : "none";
}

function sameCoord(a, b) {
  return Array.isArray(a) && Array.isArray(b) && a[0] === b[0] && a[1] === b[1];
}

function getSelectedMoves() {
  if (!state.game || !state.selectedCoord) return [];
  return (state.game.legalMoves || []).filter((m) =>
    sameCoord(m.fromCoord, state.selectedCoord)
  );
}

function setError(msg = "") {
  els.errorText.textContent = msg;
}

function updateStatusBanner() {
  const g = state.game;
  if (!g) return;

  if (g.status && g.status.tag === "Won") {
    els.statusText.textContent = `Partida terminada — Ganador: ${g.status.winner}`;
    return;
  }

  const isVsAI = els.modeSelect.value === "VsAIDTO";
  const humanSide = els.sideSelect.value;
  if (isVsAI) {
    const turnLabel = g.currentPlayer === humanSide ? "Tu turno" : "Turno de la IA";
    els.statusText.textContent = `${turnLabel} (${g.currentPlayer})`;
  } else {
    els.statusText.textContent = `Turno actual: ${g.currentPlayer}`;
  }
}

function renderBoard() {
  const g = state.game;
  els.boardEl.innerHTML = "";
  if (!g || !Array.isArray(g.board)) return;

  const selectedMoves = getSelectedMoves();
  const lastMove = g.lastMove || null;
  const allLegal = g.legalMoves || [];

  const isVsAI = els.modeSelect.value === "VsAIDTO";
  const isHumanTurn =
    (!g.status || g.status.tag !== "Won") &&
    (!isVsAI || g.currentPlayer === els.sideSelect.value);

  const captureMoves = isHumanTurn
    ? allLegal.filter((m) => Array.isArray(m.captures) && m.captures.length > 0)
    : [];

  g.board.forEach((row, r) => {
    row.forEach((sq, c) => {
      const coord = [r, c];
      const sqEl = document.createElement("div");
      const isDark = (r + c) % 2 === 1;
      sqEl.className = `square ${isDark ? "dark" : "light"}`;
      sqEl.dataset.row = String(r);
      sqEl.dataset.col = String(c);

      if (
        lastMove &&
        (sameCoord(lastMove.fromCoord, coord) || sameCoord(lastMove.toCoord, coord))
      ) {
        sqEl.classList.add("last-move");
      }

      const canCaptureFromHere = captureMoves.some((m) => sameCoord(m.fromCoord, coord));
      if (canCaptureFromHere && !sameCoord(state.selectedCoord, coord)) {
        sqEl.classList.add("must-capture");
      }

      if (sameCoord(state.selectedCoord, coord)) {
        sqEl.classList.add("selected");
      }

      const matchingDestMoves = selectedMoves.filter((m) => sameCoord(m.toCoord, coord));
      if (matchingDestMoves.length > 0) {
        const hasCapture = matchingDestMoves.some(
          (m) => Array.isArray(m.captures) && m.captures.length > 0
        );
        sqEl.classList.add(hasCapture ? "capture-target" : "legal-target");
      }

      if (sq && sq.tag === "Occupied" && sq.piece) {
        const pieceEl = document.createElement("div");
        const ownerClass = sq.piece.owner === "White" ? "white" : "black";
        const kingClass = sq.piece.rank === "King" ? "king" : "";
        pieceEl.className = `piece ${ownerClass} ${kingClass}`.trim();
        sqEl.appendChild(pieceEl);
      }

      sqEl.addEventListener("click", () => handleSquareClick(r, c));
      els.boardEl.appendChild(sqEl);
    });
  });
}

async function handleSquareClick(r, c) {
  if (state.busy || !state.game) return;
  if (state.game.status && state.game.status.tag === "Won") return;

  // Evitar enviar clics si en modo VsIA no es el turno del humano
  const isVsAI = els.modeSelect.value === "VsAIDTO";
  if (isVsAI && state.game.currentPlayer !== els.sideSelect.value) {
    setError("Espera a que la IA termine su turno.");
    return;
  }

  const clicked = [r, c];
  const selectedMoves = getSelectedMoves();
  const chosenMove = selectedMoves.find((m) => sameCoord(m.toCoord, clicked));

  if (chosenMove && state.selectedCoord) {
    await sendMove(state.selectedCoord, clicked);
    return;
  }

  const sq = state.game.board[r][c];
  const allLegal = state.game.legalMoves || [];
  const hasLegalFromHere = allLegal.some((m) => sameCoord(m.fromCoord, clicked));

  if (sq && sq.tag === "Occupied" && sq.piece && sq.piece.owner === state.game.currentPlayer) {
    if (hasLegalFromHere) {
      state.selectedCoord = clicked;
      setError("");
      renderBoard();
    } else {
      state.selectedCoord = null;
      const mustCapture = allLegal.some((m) => Array.isArray(m.captures) && m.captures.length > 0);
      setError(
        mustCapture
          ? "Captura obligatoria: debes mover una pieza que pueda capturar."
          : "Esa pieza no tiene movimientos legales disponibles."
      );
      renderBoard();
    }
  } else {
    state.selectedCoord = null;
    renderBoard();
  }
}

async function sendMove(fromCoord, toCoord) {
  state.busy = true;
  setError("");
  if (els.modeSelect.value === "VsAIDTO") {
    els.statusText.textContent = "Pensando jugada de la IA...";
  }
  try {
    const res = await fetch("/api/move", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify({ from: fromCoord, to: toCoord })
    });
    const data = await res.json();
    if (!res.ok) {
      setError(data.error || "Movimiento no válido");
      updateStatusBanner();
      return;
    }
    state.game = data;
    state.selectedCoord = null;
    updateStatusBanner();
    renderBoard();
  } catch (err) {
    setError("Error de conexión con el servidor");
    updateStatusBanner();
  } finally {
    state.busy = false;
  }
}

async function startNewGame() {
  state.busy = true;
  setError("");
  state.selectedCoord = null;

  const rawDepth = Number.parseInt(els.depthInput.value, 10);
  const clampedDepth = Number.isFinite(rawDepth) ? Math.min(8, Math.max(1, rawDepth)) : 3;
  els.depthInput.value = String(clampedDepth);

  const payload = {
    mode: els.modeSelect.value,
    humanSide: els.sideSelect.value,
    strategy: els.strategySelect.value,
    depth: clampedDepth
  };

  try {
    const res = await fetch("/api/new-game", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(payload)
    });
    if (!res.ok) {
      setError("No se pudo iniciar una nueva partida");
      return;
    }
    state.game = await res.json();
    updateStatusBanner();
    renderBoard();
  } catch (err) {
    setError("Error al contactar /api/new-game");
  } finally {
    state.busy = false;
  }
}

async function loadInitialState() {
  try {
    const res = await fetch("/api/state");
    if (res.ok) {
      state.game = await res.json();
      updateStatusBanner();
      renderBoard();
      return;
    }
  } catch (_) {
    // Si falla, intentamos iniciar partida nueva
  }
  await startNewGame();
}

els.modeSelect.addEventListener("change", () => {
  syncMenuVisibility();
  startNewGame();
});

els.sideSelect.addEventListener("change", () => {
  startNewGame();
});

els.strategySelect.addEventListener("change", () => {
  syncMenuVisibility();
  startNewGame();
});

els.depthInput.addEventListener("change", () => {
  startNewGame();
});

els.newGameBtn.addEventListener("click", () => {
  startNewGame();
});

syncMenuVisibility();
loadInitialState();