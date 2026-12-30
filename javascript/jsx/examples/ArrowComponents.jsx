import React from 'react';

const double = x => x * 2;

const add = (a, b) => {
  return a + b;
};

const Greeting = ({ name, onClick }) => {
  return (
    <div className="greeting" onClick={onClick}>
      <span>Hello, {name}!</span>
    </div>
  );
};

const List = ({ items }) => (
  <ul>
    {items.map(item => <li key={item.id}>{item.label}</li>)}
  </ul>
);

export default Greeting;
export { List, double, add };
