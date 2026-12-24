import os
import requests
import base64
import sys

# Configuration - To be filled by the user or via args
GITHUB_PAT = os.environ.get("GITHUB_PAT", "")
REPO_NAME = os.environ.get("GITHUB_REPO", "R-shiner-app")

if not GITHUB_PAT:
    print("Error: GITHUB_PAT not provided.")
    sys.exit(1)

# Files/Folders to ignore during upload
IGNORE_LIST = ['.git', '.vscode', '__pycache__', 'Git-2.52.0-64-bit.exe']

def get_user_info(headers):
    response = requests.get('https://api.github.com/user', headers=headers)
    response.raise_for_status()
    return response.json()['login']

def create_repo(headers, repo_name):
    print(f"Checking/Creating repository '{repo_name}'...")
    data = {
        "name": repo_name,
        "description": "R Shiny App for Student Mental Health Analysis",
        "private": False
    }
    response = requests.post('https://api.github.com/user/repos', headers=headers, json=data)
    if response.status_code == 201:
        print("Repository created successfully.")
    elif response.status_code == 422: # Repo already exists
        print("Repository already exists. Proceeding to upload files...")
    else:
        print(f"Failed to create repo: {response.status_code} - {response.text}")
        response.raise_for_status()

def upload_file(headers, owner, repo_name, file_path, target_path):
    print(f"Uploading {target_path}...")
    url = f"https://api.github.com/repos/{owner}/{repo_name}/contents/{target_path}"
    
    # Check if file already exists to get its SHA (required for updating)
    get_resp = requests.get(url, headers=headers)
    sha = None
    if get_resp.status_code == 200:
        resp_json = get_resp.json()
        if isinstance(resp_json, list):
            # If it's a list, find the exact file match (can happen with special chars in URL)
            for item in resp_json:
                if item.get('name') == os.path.basename(target_path):
                    sha = item.get('sha')
                    break
        else:
            sha = resp_json.get('sha')
    
    with open(file_path, "rb") as f:
        content = f.read()
    
    encoded_content = base64.b64encode(content).decode('utf-8')
    
    data = {
        "message": f"Upload {target_path}",
        "content": encoded_content
    }
    if sha:
        data['sha'] = sha
        
    put_resp = requests.put(url, headers=headers, json=data)
    if put_resp.status_code in [200, 201]:
        print(f"Successfully uploaded {target_path}")
    else:
        print(f"Failed to upload {target_path}: {put_resp.text}")

def main():
    headers = {
        "Authorization": f"token {GITHUB_PAT}",
        "Accept": "application/vnd.github.v3+json"
    }
    
    try:
        username = get_user_info(headers)
        print(f"Authenticated as {username}")
        
        create_repo(headers, REPO_NAME)
        
        base_dir = os.getcwd()
        for root, dirs, files in os.walk(base_dir):
            # Mutate dirs list to skip ignored directories
            dirs[:] = [d for d in dirs if d not in IGNORE_LIST]
            
            for file in files:
                if file in IGNORE_LIST or file == 'upload_to_github.py':
                    continue
                
                file_path = os.path.join(root, file)
                target_path = os.path.relpath(file_path, base_dir).replace('\\', '/')
                
                # Check for large files
                if os.path.getsize(file_path) > 50 * 1024 * 1024:
                    print(f"Skipping {target_path} because it is too large (>50MB).")
                    continue
                    
                upload_file(headers, username, REPO_NAME, file_path, target_path)

        print("Upload complete!")
    except Exception as e:
        print(f"An error occurred: {e}")

if __name__ == "__main__":
    main()
