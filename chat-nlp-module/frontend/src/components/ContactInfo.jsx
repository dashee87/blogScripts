import React from 'react';
import { useChat } from '../context/ChatContext';

export default function ContactInfo() {
  const { activeContactId, conversations } = useChat();
  const conv = conversations.find(
    (c) => (c.remoteJid || c.id) === activeContactId
  );

  const displayName =
    conv?.name || conv?.pushName || activeContactId?.replace(/@.*/, '') || '';

  return (
    <div className="contact-info-bar">
      <div className="contact-avatar">
        {displayName.charAt(0).toUpperCase()}
      </div>
      <div className="contact-details">
        <span className="contact-name">{displayName}</span>
        <span className="contact-id">{activeContactId}</span>
      </div>
    </div>
  );
}
