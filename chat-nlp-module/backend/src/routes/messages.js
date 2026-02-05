const express = require('express');
const router = express.Router();
const evolutionApi = require('../services/evolutionApi');
const logger = require('../utils/logger');

/**
 * POST /api/messages/send
 * Envía un mensaje de texto a través de Evolution API
 */
router.post('/send', async (req, res) => {
  try {
    const { contactId, text } = req.body;

    if (!contactId || !text) {
      return res.status(400).json({ error: 'contactId y text son requeridos' });
    }

    const result = await evolutionApi.sendText(contactId, text);

    const io = req.app.get('io');
    io.to(`chat:${contactId}`).emit('new_message', {
      id: result.key?.id || Date.now().toString(),
      contactId,
      text,
      timestamp: new Date().toISOString(),
      fromMe: true,
      type: 'text',
      status: 'sent',
    });

    res.json({ success: true, messageId: result.key?.id });
  } catch (error) {
    logger.error('Error enviando mensaje', { error: error.message });
    res.status(500).json({ error: 'Error enviando mensaje' });
  }
});

/**
 * POST /api/messages/send-media
 * Envía un archivo multimedia a través de Evolution API
 */
router.post('/send-media', async (req, res) => {
  try {
    const { contactId, mediaUrl, caption, mediaType } = req.body;

    if (!contactId || !mediaUrl) {
      return res
        .status(400)
        .json({ error: 'contactId y mediaUrl son requeridos' });
    }

    const result = await evolutionApi.sendMedia(
      contactId,
      mediaUrl,
      caption || '',
      mediaType || 'image'
    );

    res.json({ success: true, messageId: result.key?.id });
  } catch (error) {
    logger.error('Error enviando media', { error: error.message });
    res.status(500).json({ error: 'Error enviando media' });
  }
});

/**
 * GET /api/messages/contacts
 * Lista los contactos/conversaciones activas desde Evolution API
 */
router.get('/contacts', async (_req, res) => {
  try {
    const contacts = await evolutionApi.getContacts();
    res.json(contacts);
  } catch (error) {
    logger.error('Error obteniendo contactos', { error: error.message });
    res.status(500).json({ error: 'Error obteniendo contactos' });
  }
});

/**
 * GET /api/messages/history/:contactId
 * Obtiene historial de mensajes con un contacto
 */
router.get('/history/:contactId', async (req, res) => {
  try {
    const { contactId } = req.params;
    const limit = parseInt(req.query.limit, 10) || 50;
    const messages = await evolutionApi.getMessages(contactId, limit);
    res.json(messages);
  } catch (error) {
    logger.error('Error obteniendo historial', { error: error.message });
    res.status(500).json({ error: 'Error obteniendo historial' });
  }
});

module.exports = router;
