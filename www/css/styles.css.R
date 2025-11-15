/* ===== BASE STYLES ===== */
  body {
    margin: 0;
    padding: 0;
    background-color: #fff9e6;
      font-family: 'Public Sans', sans-serif;
    color: #000;
      line-height: 1.5;
  }

html {
  font-size: 62.5%;
}

/* ===== APP CONTAINER ===== */
  .app-container {
    max-width: 1400px;
    margin: 0 auto;
    padding: 2rem;
  }

/* ===== HEADER ===== */
  .app-header {
    text-align: center;
    padding: 3rem 0 2rem 0;
    border-bottom: 4px solid #000;
    margin-bottom: 3rem;
  }

.app-title {
  font-family: 'Archivo', sans-serif;
  font-size: 4rem;
  font-weight: 900;
  letter-spacing: -0.05em;
  margin: 0;
  text-transform: uppercase;
  color: #000;
}

.app-subtitle {
  font-family: 'Public Sans', sans-serif;
  font-size: 1.6rem;
  font-weight: 600;
  margin-top: 1rem;
  color: #333;
}

/* ===== CONTROL PANEL ===== */
  .control-panel {
    background: #fff;
      border: 4px solid #000;
    border-radius: 8px;
    box-shadow: 8px 8px 0 0 #000;
    padding: 2.5rem;
    margin-bottom: 3rem;
  }

.control-section {
  margin-bottom: 2.5rem;
}

.control-section:last-child {
  margin-bottom: 0;
}

.section-header {
  font-family: 'Archivo', sans-serif;
  font-size: 2rem;
  font-weight: 900;
  text-transform: uppercase;
  letter-spacing: 0.5px;
  margin: 0 0 1.5rem 0;
  padding-bottom: 1rem;
  border-bottom: 3px dashed #000;
}

.control-row {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(200px, 1fr));
  gap: 2rem;
  margin-bottom: 2rem;
}

.control-row-2 {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 2rem;
}

/* ===== FORM INPUTS ===== */
  
  /* Clean form-group wrapper */
  .form-group {
    margin-bottom: 0 !important;
  }

label {
  font-family: 'Public Sans', sans-serif;
  font-size: 1.4rem;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.3px;
  color: #333;
    margin-bottom: 0.8rem;
  display: block;
}

/* Select inputs */
  .form-control:not([type='number']), .selectize-input {
    border: 3px solid #000 !important;
    box-shadow: 3px 3px 0 0 #000 !important;
    font-family: 'Public Sans', sans-serif !important;
    font-size: 1.6rem !important;
    font-weight: 600 !important;
    padding: 1.2rem 1.4rem !important;
    border-radius: 0 !important;
    background: #fff !important;
      transition: all 0.15s ease !important;
    height: 56px !important;
  }

.form-control:not([type='number']):focus, .selectize-input.focus {
  outline: none !important;
  transform: translate(-1px, -1px) !important;
  box-shadow: 4px 4px 0 0 #000 !important;
  border-color: #ffb904 !important;
}

/* Numeric input special styling - dashed underline */
  input[type='number'] {
    border: none !important;
    border-bottom: 3px dashed #000 !important;
    box-shadow: none !important;
    font-family: 'Archivo', sans-serif !important;
    font-weight: 900 !important;
    font-size: 3.2rem !important;
    padding: 0.8rem 0 !important;
    border-radius: 0 !important;
    background: transparent !important;
    text-align: center !important;
    height: 56px !important;
    width: 100% !important;
    -moz-appearance: textfield !important;
  }

input[type='number']:focus {
  outline: none !important;
  border-bottom: 3px dashed #ffb904 !important;
}

/* Offset spinner buttons */
  input[type='number']::-webkit-inner-spin-button,
input[type='number']::-webkit-outer-spin-button {
  opacity: 1;
  height: 50px;
  cursor: pointer;
  position: absolute;
  right: -30px;
  width: 20px;
  margin: 0;
}

/* ===== BUTTONS ===== */
  .btn-primary {
    font-family: 'Archivo', sans-serif !important;
    font-size: 1.8rem !important;
    font-weight: 900 !important;
    text-transform: uppercase !important;
    letter-spacing: 0.5px !important;
    padding: 1.6rem 3rem !important;
    border: 4px solid #000 !important;
    background: #ffb904 !important;
      color: #000 !important;
      box-shadow: 6px 6px 0 0 #000 !important;
    border-radius: 0 !important;
    cursor: pointer !important;
    transition: all 0.15s ease !important;
    width: 100%;
    height: 56px;
    display: flex;
    align-items: center;
    justify-content: center;
    gap: 0.8rem;
  }

.btn-primary:hover {
  transform: translate(-2px, -2px) !important;
  box-shadow: 8px 8px 0 0 #000 !important;
  background: #ffb904 !important;
    color: #000 !important;
}

.btn-primary:active {
  transform: translate(6px, 6px) !important;
  box-shadow: 0 0 0 0 #000 !important;
}

.btn-primary:disabled {
  opacity: 0.5 !important;
  cursor: not-allowed !important;
  transform: none !important;
}

.btn-secondary {
  font-family: 'Public Sans', sans-serif !important;
  font-size: 1.4rem !important;
  font-weight: 700 !important;
  text-transform: uppercase !important;
  padding: 1rem 2rem !important;
  border: 3px solid #000 !important;
  background: #fff !important;
    color: #000 !important;
    box-shadow: 4px 4px 0 0 #000 !important;
  border-radius: 0 !important;
  cursor: pointer !important;
  transition: all 0.15s ease !important;
}

.btn-secondary:hover {
  transform: translate(-1px, -1px) !important;
  box-shadow: 5px 5px 0 0 #000 !important;
  background: #f5f5f5 !important;
}

.btn-secondary:active {
  transform: translate(4px, 4px) !important;
  box-shadow: 0 0 0 0 #000 !important;
}

/* ===== RESULTS SECTION ===== */
  .results-panel {
    background: #fff;
      border: 4px solid #000;
    border-radius: 8px;
    box-shadow: 8px 8px 0 0 #000;
    padding: 2.5rem;
    margin-bottom: 3rem;
  }

.results-header {
  display: flex;
  justify-content: space-between;
  align-items: center;
  margin-bottom: 2rem;
  padding-bottom: 1.5rem;
  border-bottom: 3px dashed #000;
}

.results-title {
  font-family: 'Archivo', sans-serif;
  font-size: 2.4rem;
  font-weight: 900;
  text-transform: uppercase;
  margin: 0;
}

.lineup-meta {
  background: #fff9e6;
    padding: 1.5rem;
  margin-bottom: 2rem;
  border: 2px solid #000;
}

.meta-row {
  display: flex;
  justify-content: space-between;
  font-size: 1.6rem;
  margin-bottom: 0.5rem;
}

.meta-row:last-child {
  margin-bottom: 0;
}

.meta-label {
  font-weight: 600;
  color: #666;
}

.meta-value {
  font-weight: 700;
  color: #000;
}

/* ===== LINEUP TABS ===== */
  .lineup-tabs {
    display: flex;
    gap: 1rem;
    margin-bottom: 2rem;
    flex-wrap: wrap;
  }

.lineup-tab {
  font-family: 'Public Sans', sans-serif;
  font-size: 1.4rem;
  font-weight: 700;
  padding: 1rem 2rem;
  border: 3px solid #000;
  background: #fff;
    color: #000;
    cursor: pointer;
  transition: all 0.15s ease;
}

.lineup-tab:hover {
  background: #f5f5f5;
}

.lineup-tab.active {
  background: #ffb904;
    box-shadow: 3px 3px 0 0 #000;
}

/* ===== REACTABLE CUSTOM STYLES ===== */
  .reactable {
    font-family: 'Public Sans', sans-serif;
    font-size: 1.4rem;
  }

.reactable .rt-thead {
  background: #000;
    color: #fff;
    font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.5px;
}

.reactable .rt-tbody .rt-tr {
  border-bottom: 1px solid #eee;
}

.reactable .rt-tbody .rt-tr:hover {
  background: #fff9e6;
}

/* ===== STAT BADGE ===== */
  .stat-badge {
    display: inline-block;
    padding: 0.4rem 0.8rem;
    background: #000;
      color: #fff;
      font-weight: 700;
    font-size: 1.2rem;
    border-radius: 4px;
    margin-left: 0.5rem;
  }

.stat-badge.positive {
  background: #4caf50;
}

.stat-badge.negative {
  background: #f44336;
}

/* ===== ALERTS ===== */
  .alert {
    padding: 1.5rem;
    margin-bottom: 2rem;
    border: 3px solid #000;
    font-size: 1.4rem;
    font-weight: 600;
  }

.alert-warning {
  background: #fff3cd;
    color: #856404;
}

.alert-success {
  background: #d4edda;
    color: #155724;
}

.alert-info {
  background: #d1ecf1;
    color: #0c5460;
}

.alert-danger {
  background: #f8d7da;
    color: #721c24;
}

/* ===== COMPARISON VIEW ===== */
  .comparison-grid {
    display: grid;
    grid-template-columns: 1fr 1fr;
    gap: 2rem;
  }

.comparison-card {
  border: 3px solid #000;
  background: #fff;
    padding: 2rem;
}

.comparison-card.highlight {
  background: #e8f5e9;
    border-color: #4caf50;
}

/* ===== UTILITY CLASSES ===== */
  .text-center {
    text-align: center;
  }

.text-right {
  text-align: right;
}

.mb-0 {
  margin-bottom: 0;
}

.mb-1 {
  margin-bottom: 1rem;
}

.mb-2 {
  margin-bottom: 2rem;
}

.mt-0 {
  margin-top: 0;
}

.mt-1 {
  margin-top: 1rem;
}

.mt-2 {
  margin-top: 2rem;
}