import axios from 'axios';
import { io } from 'socket.io-client';

const API_BASE = process.env.REACT_APP_API_URL || 'http://localhost:3001';

const api = axios.create({ baseURL: API_BASE });

export const socket = io(API_BASE, { autoConnect: false });

/**
 * Envía un mensaje de texto al contacto activo
 */
export async function sendMessage(contactId, text) {
  const res = await api.post('/api/messages/send', { contactId, text });
  return res.data;
}

/**
 * Obtiene la lista de conversaciones activas
 */
export async function getContacts() {
  const res = await api.get('/api/messages/contacts');
  return res.data;
}

/**
 * Obtiene el historial de mensajes con un contacto
 */
export async function getMessageHistory(contactId, limit = 50) {
  const res = await api.get(`/api/messages/history/${encodeURIComponent(contactId)}`, {
    params: { limit },
  });
  return res.data;
}

/**
 * Crea una oportunidad en el CRM
 */
export async function createOpportunity(data) {
  const res = await api.post('/api/crm/opportunity', data);
  return res.data;
}

/**
 * Consulta inventario de motocicletas
 */
export async function getInventory(filters = {}) {
  const res = await api.get('/api/crm/inventory', { params: filters });
  return res.data;
}
