const express = require('express');
const router = express.Router();
const crmSync = require('../services/crmSync');
const logger = require('../utils/logger');

/**
 * POST /api/crm/opportunity
 * Crea una oportunidad en el CRM con los datos extraídos del chat
 */
router.post('/opportunity', async (req, res) => {
  try {
    const {
      contactId,
      clientName,
      clientPhone,
      clientEmail,
      clientDocument,
      profession,
      motorcycleModel,
      notes,
    } = req.body;

    if (!contactId || !clientName) {
      return res
        .status(400)
        .json({ error: 'contactId y clientName son requeridos' });
    }

    const opportunity = await crmSync.createOpportunity({
      contactId,
      clientName,
      clientPhone,
      clientEmail,
      clientDocument,
      profession,
      motorcycleModel,
      notes,
    });

    res.json({ success: true, opportunity });
  } catch (error) {
    logger.error('Error creando oportunidad', { error: error.message });
    res.status(500).json({ error: 'Error creando oportunidad en CRM' });
  }
});

/**
 * GET /api/crm/inventory
 * Consulta el inventario de motocicletas desde el CRM/base de datos
 */
router.get('/inventory', async (req, res) => {
  try {
    const { brand, model } = req.query;
    const inventory = await crmSync.getInventory({ brand, model });
    res.json(inventory);
  } catch (error) {
    logger.error('Error consultando inventario', { error: error.message });
    res.status(500).json({ error: 'Error consultando inventario' });
  }
});

module.exports = router;
