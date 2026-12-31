import React from 'react';

function StatusBadge(props) {
  if (props.loading) {
    return <span className="badge loading">Loading...</span>;
  }

  if (props.error) {
    return (
      <span className="badge error">
        Error: {props.error.message}
      </span>
    );
  }

  return (
    <span className="badge ok">
      {props.items && props.items.length > 0 ? (
        <strong>{props.items.length} items</strong>
      ) : (
        <em>No items</em>
      )}
    </span>
  );
}

function Panel(props) {
  return (
    <div className="panel">
      <StatusBadge loading={props.loading} error={props.error} items={props.items} />
      {props.children}
    </div>
  );
}

export default Panel;
