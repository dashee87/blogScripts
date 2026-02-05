const axios = require('axios');
const config = require('../config');
const logger = require('../utils/logger');

const api = axios.create({
  baseURL: `${config.evolutionApi.baseUrl}`,
  headers: {
    apikey: config.evolutionApi.apiKey,
    'Content-Type': 'application/json',
  },
});

const instance = config.evolutionApi.instanceName;

/**
 * Envía un mensaje de texto a un contacto vía Evolution API
 */
async function sendText(contactId, text) {
  const response = await api.post(`/message/sendText/${instance}`, {
    number: contactId,
    text,
  });
  logger.info('Mensaje enviado', { contactId, textLength: text.length });
  return response.data;
}

/**
 * Envía un archivo multimedia a un contacto
 */
async function sendMedia(contactId, mediaUrl, caption, mediaType) {
  const response = await api.post(`/message/sendMedia/${instance}`, {
    number: contactId,
    mediatype: mediaType,
    media: mediaUrl,
    caption,
  });
  logger.info('Media enviado', { contactId, mediaType });
  return response.data;
}

/**
 * Obtiene la lista de contactos/chats de la instancia
 */
async function getContacts() {
  const response = await api.get(`/chat/findChats/${instance}`);
  return response.data;
}

/**
 * Obtiene el historial de mensajes con un contacto específico
 */
async function getMessages(contactId, limit = 50) {
  const response = await api.post(`/chat/findMessages/${instance}`, {
    where: { key: { remoteJid: contactId } },
    limit,
  });
  return response.data;
}

module.exports = { sendText, sendMedia, getContacts, getMessages };
