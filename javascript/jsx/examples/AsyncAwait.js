async function fetchUser(id) {
  const response = await fetch(`/api/users/${id}`);
  const data = await response.json();
  return data;
}

async function fetchAll(ids) {
  const results = [];
  for (const id of ids) {
    try {
      const user = await fetchUser(id);
      results.push(user);
    } catch (err) {
      console.error(err);
    }
  }
  return results;
}

const run = async () => {
  const users = await fetchAll([1, 2, 3]);
  console.log(users);
};

run();
