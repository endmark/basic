// 캔버스 설정
const canvas = document.getElementById('tetris');
const ctx = canvas.getContext('2d');
const nextCanvas = document.getElementById('next');
const nextCtx = nextCanvas.getContext('2d');

// 게임 상수
const ROWS = 20;
const COLS = 12;
const BLOCK_SIZE = 20;

// 게임 상태
let board = [];
let currentPiece = null;
let nextPiece = null;
let score = 0;
let level = 1;
let lines = 0;
let gameOver = false;
let isPaused = false;
let gameLoop = null;
let dropInterval = 1000;
let lastDropTime = 0;

// 테트로미노 모양 정의
const SHAPES = {
    I: {
        shape: [[1, 1, 1, 1]],
        color: '#00f0f0'
    },
    O: {
        shape: [[1, 1], [1, 1]],
        color: '#f0f000'
    },
    T: {
        shape: [[0, 1, 0], [1, 1, 1]],
        color: '#a000f0'
    },
    S: {
        shape: [[0, 1, 1], [1, 1, 0]],
        color: '#00f000'
    },
    Z: {
        shape: [[1, 1, 0], [0, 1, 1]],
        color: '#f00000'
    },
    J: {
        shape: [[1, 0, 0], [1, 1, 1]],
        color: '#0000f0'
    },
    L: {
        shape: [[0, 0, 1], [1, 1, 1]],
        color: '#f0a000'
    }
};

// 보드 초기화
function initBoard() {
    board = Array.from({ length: ROWS }, () => Array(COLS).fill(0));
}

// 랜덤 테트로미노 생성
function getRandomPiece() {
    const pieces = Object.keys(SHAPES);
    const randomPiece = pieces[Math.floor(Math.random() * pieces.length)];
    const piece = SHAPES[randomPiece];

    return {
        shape: piece.shape,
        color: piece.color,
        x: Math.floor(COLS / 2) - Math.floor(piece.shape[0].length / 2),
        y: 0
    };
}

// 보드 그리기
function drawBoard() {
    ctx.fillStyle = '#000';
    ctx.fillRect(0, 0, canvas.width, canvas.height);

    // 그리드 그리기
    ctx.strokeStyle = '#333';
    for (let row = 0; row < ROWS; row++) {
        for (let col = 0; col < COLS; col++) {
            ctx.strokeRect(col * BLOCK_SIZE, row * BLOCK_SIZE, BLOCK_SIZE, BLOCK_SIZE);

            if (board[row][col]) {
                ctx.fillStyle = board[row][col];
                ctx.fillRect(col * BLOCK_SIZE, row * BLOCK_SIZE, BLOCK_SIZE, BLOCK_SIZE);
                ctx.strokeStyle = '#000';
                ctx.strokeRect(col * BLOCK_SIZE, row * BLOCK_SIZE, BLOCK_SIZE, BLOCK_SIZE);
                ctx.strokeStyle = '#333';
            }
        }
    }
}

// 현재 조각 그리기
function drawPiece(piece) {
    ctx.fillStyle = piece.color;
    piece.shape.forEach((row, y) => {
        row.forEach((value, x) => {
            if (value) {
                const drawX = (piece.x + x) * BLOCK_SIZE;
                const drawY = (piece.y + y) * BLOCK_SIZE;
                ctx.fillRect(drawX, drawY, BLOCK_SIZE, BLOCK_SIZE);
                ctx.strokeStyle = '#000';
                ctx.strokeRect(drawX, drawY, BLOCK_SIZE, BLOCK_SIZE);
            }
        });
    });
}

// 다음 조각 그리기
function drawNextPiece() {
    nextCtx.fillStyle = '#000';
    nextCtx.fillRect(0, 0, nextCanvas.width, nextCanvas.height);

    if (nextPiece) {
        const offsetX = (4 - nextPiece.shape[0].length) / 2;
        const offsetY = (4 - nextPiece.shape.length) / 2;

        nextCtx.fillStyle = nextPiece.color;
        nextPiece.shape.forEach((row, y) => {
            row.forEach((value, x) => {
                if (value) {
                    nextCtx.fillRect(
                        (offsetX + x) * BLOCK_SIZE,
                        (offsetY + y) * BLOCK_SIZE,
                        BLOCK_SIZE,
                        BLOCK_SIZE
                    );
                }
            });
        });
    }
}

// 충돌 검사
function checkCollision(piece, offsetX = 0, offsetY = 0) {
    for (let y = 0; y < piece.shape.length; y++) {
        for (let x = 0; x < piece.shape[y].length; x++) {
            if (piece.shape[y][x]) {
                const newX = piece.x + x + offsetX;
                const newY = piece.y + y + offsetY;

                if (newX < 0 || newX >= COLS || newY >= ROWS) {
                    return true;
                }

                if (newY >= 0 && board[newY][newX]) {
                    return true;
                }
            }
        }
    }
    return false;
}

// 조각 이동
function movePiece(direction) {
    if (!currentPiece || gameOver || isPaused) return;

    const offsets = {
        left: [-1, 0],
        right: [1, 0],
        down: [0, 1]
    };

    const [offsetX, offsetY] = offsets[direction];

    if (!checkCollision(currentPiece, offsetX, offsetY)) {
        currentPiece.x += offsetX;
        currentPiece.y += offsetY;
        draw();
        return true;
    }

    return false;
}

// 조각 회전
function rotatePiece() {
    if (!currentPiece || gameOver || isPaused) return;

    const rotated = currentPiece.shape[0].map((_, i) =>
        currentPiece.shape.map(row => row[i]).reverse()
    );

    const previousShape = currentPiece.shape;
    currentPiece.shape = rotated;

    if (checkCollision(currentPiece)) {
        currentPiece.shape = previousShape;
    }

    draw();
}

// 조각 고정
function lockPiece() {
    currentPiece.shape.forEach((row, y) => {
        row.forEach((value, x) => {
            if (value) {
                const boardY = currentPiece.y + y;
                const boardX = currentPiece.x + x;
                if (boardY >= 0) {
                    board[boardY][boardX] = currentPiece.color;
                }
            }
        });
    });

    clearLines();
    currentPiece = nextPiece;
    nextPiece = getRandomPiece();

    if (checkCollision(currentPiece)) {
        gameOver = true;
        alert('게임 오버! 점수: ' + score);
        stopGame();
    }

    draw();
}

// 줄 제거
function clearLines() {
    let linesCleared = 0;

    for (let row = ROWS - 1; row >= 0; row--) {
        if (board[row].every(cell => cell !== 0)) {
            board.splice(row, 1);
            board.unshift(Array(COLS).fill(0));
            linesCleared++;
            row++;
        }
    }

    if (linesCleared > 0) {
        lines += linesCleared;
        score += linesCleared * 100 * level;
        level = Math.floor(lines / 10) + 1;
        dropInterval = Math.max(100, 1000 - (level - 1) * 100);
        updateScore();
    }
}

// 즉시 낙하
function hardDrop() {
    if (!currentPiece || gameOver || isPaused) return;

    while (movePiece('down')) {
        score += 2;
    }
    updateScore();
    lockPiece();
}

// 점수 업데이트
function updateScore() {
    document.getElementById('score').textContent = score;
    document.getElementById('level').textContent = level;
    document.getElementById('lines').textContent = lines;
}

// 그리기
function draw() {
    drawBoard();
    if (currentPiece) {
        drawPiece(currentPiece);
    }
    drawNextPiece();
}

// 게임 루프
function update(timestamp) {
    if (gameOver || isPaused) return;

    if (timestamp - lastDropTime > dropInterval) {
        if (!movePiece('down')) {
            lockPiece();
        }
        lastDropTime = timestamp;
    }

    gameLoop = requestAnimationFrame(update);
}

// 게임 시작
function startGame() {
    initBoard();
    score = 0;
    level = 1;
    lines = 0;
    gameOver = false;
    isPaused = false;
    dropInterval = 1000;
    lastDropTime = 0;

    currentPiece = getRandomPiece();
    nextPiece = getRandomPiece();

    updateScore();
    draw();

    if (gameLoop) {
        cancelAnimationFrame(gameLoop);
    }
    gameLoop = requestAnimationFrame(update);

    document.getElementById('startBtn').textContent = '재시작';
}

// 게임 정지
function stopGame() {
    if (gameLoop) {
        cancelAnimationFrame(gameLoop);
        gameLoop = null;
    }
}

// 일시정지
function togglePause() {
    if (gameOver || !currentPiece) return;

    isPaused = !isPaused;
    document.getElementById('pauseBtn').textContent = isPaused ? '계속하기' : '일시정지';

    if (!isPaused) {
        lastDropTime = performance.now();
        gameLoop = requestAnimationFrame(update);
    } else {
        if (gameLoop) {
            cancelAnimationFrame(gameLoop);
        }
    }
}

// 키보드 이벤트
document.addEventListener('keydown', (e) => {
    if (gameOver || !currentPiece) return;

    switch(e.key) {
        case 'ArrowLeft':
            e.preventDefault();
            movePiece('left');
            break;
        case 'ArrowRight':
            e.preventDefault();
            movePiece('right');
            break;
        case 'ArrowDown':
            e.preventDefault();
            if (movePiece('down')) {
                score += 1;
                updateScore();
            }
            break;
        case 'ArrowUp':
            e.preventDefault();
            rotatePiece();
            break;
        case ' ':
            e.preventDefault();
            hardDrop();
            break;
        case 'p':
        case 'P':
            e.preventDefault();
            togglePause();
            break;
    }
});

// 버튼 이벤트
document.getElementById('startBtn').addEventListener('click', startGame);
document.getElementById('pauseBtn').addEventListener('click', togglePause);

// 초기 보드 그리기
initBoard();
draw();
