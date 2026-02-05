import React from 'react';
import { useChat } from '../context/ChatContext';
import MessageList from './MessageList';
import MessageInput from './MessageInput';
import ContactInfo from './ContactInfo';

export default function ChatPanel() {
  const { activeContactId, loadingMessages } = useChat();

  if (!activeContactId) {
    return (
      <div className="chat-panel empty">
        <div className="empty-state">
          <h3>Selecciona una conversación</h3>
          <p>Elige un contacto del panel izquierdo para ver los mensajes</p>
        </div>
      </div>
    );
  }

  return (
    <div className="chat-panel">
      <ContactInfo />
      {loadingMessages ? (
        <div className="loading-state">Cargando mensajes...</div>
      ) : (
        <MessageList />
      )}
      <MessageInput />
    </div>
  );
}
