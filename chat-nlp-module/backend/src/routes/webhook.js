const express = require('express');
const router = express.Router();
const logger = require('../utils/logger');
const nlpExtractor = require('../services/nlpExtractor');

/**
 * POST /api/webhook/evolution
 * Recibe eventos de Evolution API (mensajes entrantes, status updates, etc.)
 */
router.post('/evolution', async (req, res) => {
  try {
    const event = req.body;
    const io = req.app.get('io');

    logger.info('Webhook recibido de Evolution API', {
      event: event.event,
      instance: event.instance,
    });

    if (event.event === 'messages.upsert') {
      const message = event.data;
      const contactId = message.key?.remoteJid;
      const isFromMe = message.key?.fromMe || false;
      const text =
        message.message?.conversation ||
        message.message?.extendedTextMessage?.text ||
        '';

      const chatMessage = {
        id: message.key?.id,
        contactId,
        text,
        timestamp: message.messageTimestamp
          ? new Date(message.messageTimestamp * 1000).toISOString()
          : new Date().toISOString(),
        fromMe: isFromMe,
        type: 'text',
        status: 'received',
      };

      // Run NLP extraction on incoming client messages
      if (!isFromMe && text) {
        const extracted = nlpExtractor.extract(text);
        if (Object.keys(extracted).length > 0) {
          chatMessage.extractedData = extracted;
          logger.info('Datos extraídos por NLP', { contactId, extracted });
        }
      }

      // Emit to all advisors watching this conversation
      io.to(`chat:${contactId}`).emit('new_message', chatMessage);

      // Also emit to the global conversation list for unread indicators
      io.emit('conversation_update', {
        contactId,
        lastMessage: text,
        timestamp: chatMessage.timestamp,
        fromMe: isFromMe,
      });
    }

    if (event.event === 'messages.update') {
      const update = event.data;
      io.emit('message_status_update', update);
    }

    res.status(200).json({ received: true });
  } catch (error) {
    logger.error('Error procesando webhook', { error: error.message });
    res.status(500).json({ error: 'Error procesando evento' });
  }
});

module.exports = router;
