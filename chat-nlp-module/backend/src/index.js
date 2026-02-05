const express = require('express');
const http = require('http');
const cors = require('cors');
const { Server } = require('socket.io');
const config = require('./config');
const logger = require('./utils/logger');
const webhookRoutes = require('./routes/webhook');
const messagesRoutes = require('./routes/messages');
const crmRoutes = require('./routes/crm');

const app = express();
const server = http.createServer(app);

const io = new Server(server, {
  cors: { origin: config.frontendOrigin, methods: ['GET', 'POST'] },
});

// Middleware
app.use(cors({ origin: config.frontendOrigin }));
app.use(express.json());

// Expose io instance to routes
app.set('io', io);

// Routes
app.use('/api/webhook', webhookRoutes);
app.use('/api/messages', messagesRoutes);
app.use('/api/crm', crmRoutes);

// Health check
app.get('/health', (_req, res) => res.json({ status: 'ok' }));

// Socket.IO connection handling
io.on('connection', (socket) => {
  logger.info(`Asesor conectado: ${socket.id}`);

  socket.on('join_conversation', (contactId) => {
    socket.join(`chat:${contactId}`);
    logger.info(`Socket ${socket.id} unido a chat:${contactId}`);
  });

  socket.on('leave_conversation', (contactId) => {
    socket.leave(`chat:${contactId}`);
  });

  socket.on('disconnect', () => {
    logger.info(`Asesor desconectado: ${socket.id}`);
  });
});

server.listen(config.port, () => {
  logger.info(`Backend escuchando en puerto ${config.port}`);
});
