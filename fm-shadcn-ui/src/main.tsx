import { StrictMode } from 'react'
import ReactDOM from 'react-dom/client'
import { FmApp } from './fm/app'
import './styles/index.css'

ReactDOM.createRoot(document.getElementById('root')!).render(
  <StrictMode>
    <FmApp />
  </StrictMode>
)
