import React from 'react';
import { useChat } from '../context/ChatContext';

export default function ConversationList() {
  const { conversations, activeContactId, setActiveContact } = useChat();

  if (!conversations.length) {
    return <div className="empty-state">No hay conversaciones activas</div>;
  }

  return (
    <ul className="conversation-list">
      {conversations.map((conv) => {
        const contactId = conv.remoteJid || conv.id;
        const displayName =
          conv.name || conv.pushName || contactId.replace(/@.*/, '');
        const isActive = contactId === activeContactId;

        return (
          <li
            key={contactId}
            className={`conversation-item ${isActive ? 'active' : ''}`}
            onClick={() => setActiveContact(contactId)}
          >
            <div className="conversation-avatar">
              {displayName.charAt(0).toUpperCase()}
            </div>
            <div className="conversation-info">
              <span className="conversation-name">{displayName}</span>
              {conv.lastMessage && (
                <span className="conversation-preview">
                  {conv.lastMessage.substring(0, 50)}
                  {conv.lastMessage.length > 50 ? '...' : ''}
                </span>
              )}
            </div>
          </li>
        );
      })}
    </ul>
  );
}
