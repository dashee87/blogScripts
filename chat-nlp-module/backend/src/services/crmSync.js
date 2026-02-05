const axios = require('axios');
const config = require('../config');
const logger = require('../utils/logger');

const api = axios.create({
  baseURL: config.crm.baseUrl,
  headers: {
    Authorization: `Bearer ${config.crm.apiKey}`,
    'Content-Type': 'application/json',
  },
});

/**
 * Crea una oportunidad de venta en el CRM vinculando los datos
 * extraídos del chat por el módulo NLP.
 */
async function createOpportunity(data) {
  const payload = {
    title: `Oportunidad - ${data.clientName}`,
    contact: {
      name: data.clientName,
      phone: data.clientPhone || data.contactId,
      email: data.clientEmail || '',
      document: data.clientDocument || '',
    },
    details: {
      profession: data.profession || '',
      motorcycleModel: data.motorcycleModel || '',
      source: 'whatsapp-chat',
      notes: data.notes || '',
    },
    status: 'new',
    createdAt: new Date().toISOString(),
  };

  try {
    const response = await api.post('/api/opportunities', payload);
    logger.info('Oportunidad creada en CRM', {
      opportunityId: response.data.id,
      client: data.clientName,
    });
    return response.data;
  } catch (error) {
    logger.error('Error al crear oportunidad en CRM', {
      error: error.message,
      status: error.response?.status,
    });
    throw error;
  }
}

/**
 * Consulta el inventario de motocicletas disponible.
 * Puede filtrar por marca y/o modelo.
 */
async function getInventory({ brand, model } = {}) {
  const params = {};
  if (brand) params.brand = brand;
  if (model) params.model = model;

  try {
    const response = await api.get('/api/inventory', { params });
    return response.data;
  } catch (error) {
    logger.error('Error al consultar inventario', {
      error: error.message,
    });
    throw error;
  }
}

module.exports = { createOpportunity, getInventory };
