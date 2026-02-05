import React from 'react';
import { ChatProvider } from './context/ChatContext';
import ConversationList from './components/ConversationList';
import ChatPanel from './components/ChatPanel';
import ExtractedDataPanel from './components/ExtractedDataPanel';
import InventoryPanel from './components/InventoryPanel';

export default function App() {
  return (
    <ChatProvider>
      <div className="app-container">
        <aside className="sidebar">
          <div className="sidebar-header">
            <h2>Conversaciones</h2>
          </div>
          <ConversationList />
        </aside>

        <main className="chat-main">
          <ChatPanel />
        </main>

        <aside className="info-panel">
          <ExtractedDataPanel />
          <InventoryPanel />
        </aside>
      </div>
    </ChatProvider>
  );
}
